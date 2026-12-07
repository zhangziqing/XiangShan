// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3.Data._
import chisel3._
import chisel3.experimental.{annotate, ChiselAnnotation}
import chisel3.stage.ChiselGeneratorAnnotation
import chisel3.util.HasBlackBoxInline
import circt.stage.FirtoolOption
import firrtl.annotations.{Annotation, NoTargetAnnotation}
import firrtl.options.{HasShellOptions, ShellOption, Unserializable}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import scala.collection.immutable.ListMap
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters._
import utils.QueueModel.{FieldOf, IntentionCallback, Storage}

/** Software implementation selected by the generation scope for Storage calls.
  * Bool and AsyncReset inputs are both sampled at the storage clock's rising edge.
  * Cycle correspondence starts after initialization reset has covered a rising
  * edge of every storage clock, including gated clocks. Reset-time transactions
  * and asynchronous pulses between edges are outside this model's contract.
  * Direct construction remains available for explicit backend verification.
  */
class ModelStorage[T <: Data](
  gen: T, entries: Int, initContents: Option[Seq[T]] = None,
  readBridge: StorageReadBridgeMode = StorageReadBridgeMode.PerRead
)(
  implicit session: StorageIRSession
) extends Storage[T](entries) {
  private val owner = Module.currentModule match {
    case Some(module: IntentionCallback) => module
    case _ => throw new IllegalArgumentException("ModelStorage requires an IntentionCallback module")
  }
  private val clock = Module.clock
  private val reset = Module.reset
  require(entries > 0, "Storage capacity must be positive")
  private val layout = StorageLayout.fromData(gen)
  require(layout.totalWidth <= 64, "ModelStorage supports entries of at most 64 bits")
  private val initial: InitialState = initContents match {
    case None => UnspecifiedInitialState
    case Some(values) =>
      require(values.size == entries, "initial contents must describe every entry")
      chisel3.StorageLiteral.initial(values, layout)
  }
  private val builder = new StorageIRBuilder(session.allocate(), entries, layout, initial)
  private val wires = ArrayBuffer.empty[UInt]
  private val reads = ArrayBuffer.empty[StorageReadBridge]
  private val functionQueries = ArrayBuffer.empty[StorageFunctionQueryBridge]
  private val batchReads = ArrayBuffer.empty[(ValueId, UInt)]
  private val connections = ArrayBuffer.empty[(Data, Data)]

  private def source: SourceLoc = {
    val frame = Thread.currentThread().getStackTrace.find { f =>
      val name = f.getClassName
      f.getLineNumber > 0 && f.getFileName != null && f.getFileName != "ModelStorage.scala" &&
        !Seq("java.", "scala.", "chisel3.").exists(name.startsWith)
    }.getOrElse(throw new IllegalArgumentException("Storage operation has no source location"))
    SourceLoc(frame.getFileName, frame.getLineNumber)
  }
  private def context(): Unit = {
    require(Module.currentModule.contains(owner), "ModelStorage operations must remain in their owning module")
    require(Module.clock eq clock, "ModelStorage does not support per-operation clock overrides")
    require(Module.reset eq reset, "ModelStorage does not support per-operation reset overrides")
  }
  private def capture(data: UInt, width: Int, tpe: StorageType): ValueId = {
    val wire = Wire(UInt(width.W))
    wire := data
    wires += wire
    builder.capture(wire, tpe)
  }
  private def address(index: UInt): ValueId = {
    require(index.getWidth > 0 && index.getWidth <= 64, "ModelStorage index width must be in 1..64")
    capture(index, index.getWidth, UIntType(index.getWidth))
  }
  private def query[D <: Data](
    index: UInt, prototype: D, path: Option[Vector[FieldStep]], location: SourceLoc
  ): D = {
    context()
    val capturedIndex = address(index)
    val width = prototype.getWidth
    val value = readBridge match {
      case StorageReadBridgeMode.PerRead =>
        val bridge = Module(new StorageReadBridge(width, builder.id, builder.nextOp, path.nonEmpty))
        bridge.io.index := index
        reads += bridge
        bridge.io.value
      case StorageReadBridgeMode.PerStorage =>
        val result = Wire(UInt(width.W))
        wires += result
        batchReads += capturedIndex -> result
        result
    }
    builder.read(capturedIndex, value, location, path)
    value.asTypeOf(prototype).readOnly
  }
  override final def read(index: Int): T = {
    require(index >= 0 && index < entries, "static storage index is out of range")
    query(index.U, gen, None, source)
  }
  override final def read(index: UInt): T = query(index, gen, None, source)

  override final def readField[D <: Data](index: Int, field: FieldOf[T, D]): D = {
    require(index >= 0 && index < entries, "static storage index is out of range")
    query(index.U, field.select(gen.cloneType), Some(StorageLayout.path(field.path)), source)
  }
  override final def readField[D <: Data](index: UInt, field: FieldOf[T, D]): D =
    query(index, field.select(gen.cloneType), Some(StorageLayout.path(field.path)), source)

  private def recordWrite[D <: Data](
    index: UInt, prototype: D, content: D, path: Option[Vector[FieldStep]], location: SourceLoc
  ): Unit = {
    context()
    val guard = capture(when.cond.asUInt, 1, UIntType(1))
    val capturedIndex = address(index)
    val normalized = Wire(prototype.cloneType)
    normalized := content
    val tpe = path.map(StorageLayout.field(layout, _)._1).getOrElse(layout.shape)
    val value = capture(normalized.asUInt, StorageLayout.width(tpe), tpe)
    builder.write(guard, capturedIndex, value, path, location)
  }
  override final def write(index: UInt, content: T): Unit =
    recordWrite(index, gen, content, None, source)
  override final def writeField[D <: Data](index: UInt, field: FieldOf[T, D], content: D): Unit =
    recordWrite(index, field.select(gen.cloneType), content, Some(StorageLayout.path(field.path)), source)

  private def predicate[P](
    f: (T, P) => Bool, param: P, location: SourceLoc
  ): (FunctionId, Vector[ValueId]) = {
    def capturePredicate(inputs: Vector[Data])(rebuild: Vector[Data] => P): (FunctionId, Vector[ValueId]) = {
      val (fid, _) = builder.function(() => gen.cloneType, inputs.map(data => () => data.cloneType),
        (entry: T, args: Vector[Data]) => f(entry, rebuild(args)), None, location)
      val values = inputs.map { data =>
        val paramLayout = StorageLayout.fromData(data)
        capture(data.asUInt, paramLayout.totalWidth, paramLayout.shape)
      }
      (fid, values)
    }
    param match {
      case data: Data => capturePredicate(Vector(data))(_.head.asInstanceOf[P])
      case tuple: Product if tuple.getClass.getName == s"scala.Tuple${tuple.productArity}" =>
        val inputs = tuple.productIterator.map {
          case data: Data => data
          case _ => throw new IllegalArgumentException("CAM tuple elements must be Chisel Data")
        }.toVector
        // Rebuild the Scala 2 tuple from the callback's own input ports at elaboration.
        val constructor = tuple.getClass.getConstructor(Vector.fill(inputs.size)(classOf[Object]): _*)
        capturePredicate(inputs)(args => constructor.newInstance(args: _*).asInstanceOf[P])
      case _: Int | _: Long | _: Short | _: Byte | _: Boolean | _: Char | _: String | _: BigInt | () =>
        capturePredicate(Vector.empty)(_ => param)
      case _ => throw new IllegalArgumentException("CAM parameter must be Data, a tuple of Data, or an immutable Scala scalar")
    }
  }
  private def queryFunction(
    function: FunctionId, params: Vector[ValueId], types: Vector[StorageType],
    enabled: Option[ValueId] = None, checkOverflow: Boolean = false
  ): Vector[UInt] = {
    val bridge = Module(new StorageFunctionQueryBridge(builder.id, builder.nextOp, function,
      params.map(builder.data(_).getWidth), types.map(StorageLayout.width), checkOverflow))
    functionQueries += bridge
    // Use the caller's clock, reset and when scope, just like RegStorage.camRead.
    if (checkOverflow) chisel3.assert(!bridge.io.overflow, "camRead hit count exceeds maxHits")
    val active = enabled.getOrElse(capture(true.B.asUInt, 1, UIntType(1)))
    connections += bridge.io.active -> builder.data(active)
    params.zipWithIndex.foreach { case (value, i) => connections += bridge.io.parameter(i) -> builder.data(value) }
    types.indices.map(bridge.io.value).toVector
  }
  override final def update(f: T => T): Unit = {
    context()
    val location = source
    val guard = capture(when.cond.asUInt, 1, UIntType(1))
    val (fid, _) = builder.function(() => gen.cloneType, Vector.empty,
      (entry: T, _: Vector[Data]) => f(entry), Some(() => gen.cloneType), location)
    builder.update(guard, fid, location)
  }
  override final def updateField[D <: Data](field: FieldOf[T, D], f: D => D): Unit = {
    context()
    val location = source
    val prototype = field.select(gen.cloneType)
    val guard = capture(when.cond.asUInt, 1, UIntType(1))
    val (fid, _) = builder.function(() => prototype.cloneType, Vector.empty,
      (member: D, _: Vector[Data]) => f(member), Some(() => prototype.cloneType), location)
    builder.update(guard, fid, location, Some(StorageLayout.path(field.path)))
  }
  override final def foreach[A <: Data](f: T => A): Seq[A] = {
    context()
    val location = source
    val (fid, prototype) = builder.function(() => gen.cloneType, Vector.empty,
      (entry: T, _: Vector[Data]) => f(entry), None, location)
    val tpe = StorageLayout.fromData(prototype).shape
    val results = queryFunction(fid, Vector.empty, Vector.fill(entries)(tpe))
    builder.foreach(fid, results.map(x => x: Data), tpe, location)
    results.map(_.asTypeOf(prototype).readOnly)
  }
  override final def foreachField[D <: Data, A <: Data](field: FieldOf[T, D], f: D => A): Seq[A] = {
    context()
    val location = source
    val input = field.select(gen.cloneType)
    val (fid, prototype) = builder.function(() => input.cloneType, Vector.empty,
      (member: D, _: Vector[Data]) => f(member), None, location)
    val tpe = StorageLayout.fromData(prototype).shape
    val results = queryFunction(fid, Vector.empty, Vector.fill(entries)(tpe))
    builder.foreach(fid, results.map(x => x: Data), tpe, location, Some(StorageLayout.path(field.path)))
    results.map(_.asTypeOf(prototype).readOnly)
  }
  private def camQuery[P](
    f: (T, P) => Bool, param: P, query: CamQuery, location: SourceLoc, enabled: Option[Bool] = None
  ): Vector[UInt] = {
    context()
    val (fid, params) = predicate(f, param, location)
    val types = query match {
      case AnyMatch => Vector(UIntType(1))
      case HitVector => Vector.fill(entries)(UIntType(1))
      case HitIndices => Vector.fill(entries)(UIntType(math.max(1, BigInt(entries).bitLength)))
      case ReadMatches(n) =>
        require(n > 0 && n <= entries, "camRead maxHits must be between 1 and entries")
        Vector.fill(n)(Vector(layout.shape, UIntType(1))).flatten
    }
    val active = enabled.map(e => capture(e.asUInt, 1, UIntType(1)))
    val results = queryFunction(fid, params, types, active, query.isInstanceOf[ReadMatches])
    builder.camQuery(query, fid, params,
      results.zip(types).map { case (d, t) => (d: Data) -> t }, location, active)
    results
  }
  override final def camAny[A](f: (T, A) => Bool, arg: A, enabled: Bool): Bool =
    camQuery(f, arg, AnyMatch, source, Some(enabled)).head.asBool.readOnly
  override final def camHitVec[A](f: (T, A) => Bool, arg: A, enabled: Bool): Seq[Bool] =
    camQuery(f, arg, HitVector, source, Some(enabled)).map(_.asBool.readOnly)
  override final def camHitIdx[A](f: (T, A) => Bool, arg: A): Seq[UInt] =
    camQuery(f, arg, HitIndices, source).map(_.readOnly)
  override final def camRead[A](f: (T, A) => Bool, arg: A, maxHits: Int): Seq[(T, Bool)] =
    camQuery(f, arg, ReadMatches(maxHits), source).grouped(2)
      .map(pair => (pair(0).asTypeOf(gen).readOnly, pair(1).asBool.readOnly)).toVector
  private def recordCamWrite[P, D <: Data](
    f: (T, P) => Bool, param: P, prototype: D, content: D,
    path: Option[Vector[FieldStep]], location: SourceLoc
  ): Unit = {
    context()
    val (fid, params) = predicate(f, param, location)
    val guard = capture(when.cond.asUInt, 1, UIntType(1))
    val normalized = Wire(prototype.cloneType)
    normalized := content
    val tpe = path.map(StorageLayout.field(layout, _)._1).getOrElse(layout.shape)
    val value = capture(normalized.asUInt, StorageLayout.width(tpe), tpe)
    builder.camWrite(fid, guard, params, path, value, location)
  }
  override final def camWrite[P](f: (T, P) => Bool, param: P, content: T): Unit =
    recordCamWrite(f, param, gen, content, None, source)
  override final def camWrite[P, D <: Data](f: (T, P) => Bool, param: P, field: FieldOf[T, D], content: D): Unit =
    recordCamWrite(f, param, field.select(gen.cloneType), content, Some(StorageLayout.path(field.path)), source)

  owner.registerIntentionCallback(() => {
    val ports = builder.writes
    val widths = ports.map(port => builder.data(port.index).getWidth -> builder.data(port.value).getWidth)
    val callbackInputs = StorageDPIEmitter.callbackOperands(builder.operations)
    val extraWidths = callbackInputs.map { case (name, value) => name -> builder.data(value).getWidth }
    val cycle = Module(new StorageCycleBridge(builder.id, widths, initial != UnspecifiedInitialState,
      extraWidths, StorageDPIEmitter.callbackGuards(builder.operations)))
    callbackInputs.foreach { case (name, value) => connections += cycle.io.extra(name) -> builder.data(value) }
    cycle.io.clock := clock
    // Preserve the source reset type; only the co-sim bridge samples its level.
    // This deliberately models AsyncReset at clock edges, not at reset edges.
    cycle.io.reset := reset.asBool
    ports.zipWithIndex.foreach { case (port, i) =>
      connections ++= Seq(cycle.io.guard(i) -> builder.data(port.guard),
        cycle.io.index(i) -> builder.data(port.index), cycle.io.value(i) -> builder.data(port.value))
    }
    reads.foreach(r => connections += r.io.epoch -> cycle.io.epoch)
    functionQueries.foreach(r => connections += r.io.epoch -> cycle.io.epoch)
    if (batchReads.nonEmpty) {
      val batch = Module(new StorageReadBatchBridge(layout.totalWidth, builder.id, batchReads.size))
      connections += batch.io.epoch -> cycle.io.epoch
      batchReads.zipWithIndex.foreach { case ((index, result), i) =>
        connections ++= Seq(batch.io.index(i) -> builder.data(index), result -> batch.io.value(i))
      }
    }
    builder.closeCapture()
    annotate(new ChiselAnnotation {
      def toFirrtl: Annotation = StorageWiringAnnotation(owner.name,
        wires.map(_.toTarget.ref).toVector, (reads.map(_.instanceName) ++ functionQueries.map(_.instanceName)).toVector,
        reads.map(_.io.index.toRelativeTarget(Some(owner))).toVector,
        connections.map { case (sink, src) =>
          sink.toRelativeTarget(Some(owner)) -> src.toRelativeTarget(Some(owner))
        }.toVector)
    })
    annotate(new ChiselAnnotation {
      def toFirrtl: Annotation = StoragePendingIRAnnotation(() => {
        val ir = builder.seal(owner.toAbsoluteTarget.serialize,
          SignalRef(clock.toAbsoluteTarget.serialize, UIntType(1)),
          ResetSpec(SignalRef(reset.toAbsoluteTarget.serialize, UIntType(1)),
            synchronous = true, activeHigh = true),
          data => SignalRef(data.toAbsoluteTarget.serialize, UIntType(data.getWidth)), session.functions)
        session.record(ir)
      })
    })
  })
}

sealed trait StorageReadBridgeMode
object StorageReadBridgeMode {
  case object PerRead extends StorageReadBridgeMode
  case object PerStorage extends StorageReadBridgeMode
}

/** One pure current-state query per source read, independent of entry count. */
class StorageReadBridge(width: Int, storageId: StorageId, opId: OpId, field: Boolean = false)
  extends BlackBox with HasBlackBoxInline {
  require(width > 0 && width <= 64, "DPI read width must be in 1..64")
  override def desiredName: String = s"StorageReadBridge_${storageId.value}_${opId.value}"
  val io = IO(new Bundle {
    val epoch = Input(Bool())
    val index = Input(UInt(64.W))
    val value = Output(UInt(width.W))
  })
  private val queryName = if (field) StorageDPIEmitter.readFieldName(storageId, opId)
    else StorageDPIEmitter.readName(storageId)
  setInline(s"$desiredName.sv",
    s"""module $desiredName(
       |  input epoch, input [63:0] index,
       |  output logic [${width - 1}:0] value
       |);
       |  import "DPI-C" function longint unsigned $queryName(
       |    input longint unsigned index, input bit epoch);
       |  always_comb begin
       |    value = $width'($queryName(index, epoch));
       |  end
       |endmodule
       |""".stripMargin)
}

private[IntentionModel] class StorageReadBatchIO(width: Int, count: Int) extends Record {
  val elements = ListMap((Seq("epoch" -> Input(Bool())) ++ (0 until count).flatMap(i => Seq(
    s"index_$i" -> Input(UInt(64.W)), s"value_$i" -> Output(UInt(width.W))
  ))): _*)
  def epoch: Bool = elements("epoch").asInstanceOf[Bool]
  def index(i: Int): UInt = elements(s"index_$i").asInstanceOf[UInt]
  def value(i: Int): UInt = elements(s"value_$i").asInstanceOf[UInt]
}

/** All read sites share one query boundary. Any address change refreshes every port. */
private[IntentionModel] class StorageReadBatchBridge(width: Int, storageId: StorageId, count: Int)
  extends BlackBox with HasBlackBoxInline {
  require(width > 0 && width <= 64, "DPI read width must be in 1..64")
  require(count > 0, "A batch read bridge requires at least one read")
  override def desiredName: String = s"StorageReadBatchBridge_${storageId.value}"
  val io = IO(new StorageReadBatchIO(width, count))
  private val ports = (0 until count).map(i =>
    s", input [63:0] index_$i, output logic [${width - 1}:0] value_$i").mkString
  private val args = (0 until count).map(i =>
    s", input longint unsigned index_$i, output longint unsigned bits_$i").mkString
  private val words = (0 until count).map(i => s"longint unsigned bits_$i;").mkString("\n")
  private val inputs = (0 until count).map(i => s", index_$i, bits_$i").mkString
  private val outputs = (0 until count).map(i => s"value_$i = bits_$i[${width - 1}:0];").mkString("\n")
  setInline(s"$desiredName.sv",
    s"""module $desiredName(input epoch$ports);
       |  import "DPI-C" function void ${StorageDPIEmitter.readBatchName(storageId)}(input bit epoch$args);
       |  $words
       |  always_comb begin
       |    ${StorageDPIEmitter.readBatchName(storageId)}(epoch$inputs);
       |    $outputs
       |  end
       |endmodule
       |""".stripMargin)
}

class StorageCycleIO(widths: Vector[(Int, Int)], extras: Vector[(String, Int)] = Vector.empty) extends Record {
  val elements = ListMap((Seq(
    "clock" -> Input(Clock()), "reset" -> Input(Bool()),
    "epoch" -> Output(Bool())
  ) ++ widths.zipWithIndex.flatMap { case ((index, value), i) => Seq(
    s"guard_$i" -> Input(Bool()), s"index_$i" -> Input(UInt(index.W)), s"value_$i" -> Input(UInt(value.W))
  ) } ++ extras.map { case (name, width) => name -> Input(UInt(width.W)) }): _*)
  def extra(name: String): UInt = elements(name).asInstanceOf[UInt]
  def clock: Clock = elements("clock").asInstanceOf[Clock]
  def reset: Bool = elements("reset").asInstanceOf[Bool]
  def epoch: Bool = elements("epoch").asInstanceOf[Bool]
  def guard(i: Int): Bool = elements(s"guard_$i").asInstanceOf[Bool]
  def index(i: Int): UInt = elements(s"index_$i").asInstanceOf[UInt]
  def value(i: Int): UInt = elements(s"value_$i").asInstanceOf[UInt]
}

/** Computes an unpublished state version at the edge; NBA switches read visibility.
  * Reads using the old epoch remain stable until downstream registers sample.
  * Reset is sampled only at a clock edge, even when its source is asynchronous.
  */
class StorageCycleBridge(
  storageId: StorageId, widths: Vector[(Int, Int)], initialized: Boolean,
  extras: Vector[(String, Int)] = Vector.empty, extraGuards: Vector[String] = Vector.empty
)
  extends BlackBox with HasBlackBoxInline {
  override def desiredName: String = s"StorageCycleBridge_${storageId.value}"
  val io = IO(new StorageCycleIO(widths, extras))
  private val arguments = StorageDPIEmitter.cycleArguments(widths, extras)
  private val args = arguments.map { case (name, width) =>
    val tpe = if (width == 1) "bit" else "longint unsigned"
    s", input $tpe $name"
  }.mkString
  private val inputs = arguments.map { case (name, width) =>
    if (width == 1) s", $name" else s", 64'($name)"
  }.mkString
  private val active = {
    val events = (if (initialized) Seq("reset") else Seq.empty) ++ widths.indices.map(i => s"guard_$i") ++ extraGuards
    if (events.isEmpty) "1'b0" else events.mkString(" || ")
  }
  private val svPorts = arguments.tail.map { case (name, width) =>
    if (width == 1) s", input $name" else s", input [${width - 1}:0] $name"
  }.mkString
  setInline(s"$desiredName.sv",
    s"""module $desiredName(
       |  input clock, input reset,
       |  output bit epoch$svPorts
       |);
       |  import "DPI-C" function void ${StorageDPIEmitter.cycleName(storageId)}(input bit epoch$args);
       |  initial begin
       |    epoch = 0;
       |  end
       |  always @(posedge clock) begin
       |    if ($active) begin
       |      ${StorageDPIEmitter.cycleName(storageId)}(epoch$inputs);
       |      epoch <= ~epoch;
       |    end
       |  end
       |endmodule
       |""".stripMargin)
}

/** C++ consumes only sealed descriptors; SV/C signatures share this emitter. */
object StorageDPIEmitter {
  def readName(id: StorageId): String = s"intention_storage_read_${id.value}"
  def readFieldName(id: StorageId, op: OpId): String = s"intention_storage_read_field_${id.value}_${op.value}"
  def readBatchName(id: StorageId): String = s"intention_storage_read_batch_${id.value}"
  def cycleName(id: StorageId): String = s"intention_storage_cycle_${id.value}"

  /** Keep the direct DPI argument order and widths identical in SV and C++. */
  private[IntentionModel] def cycleArguments(
    writes: Vector[(Int, Int)], extras: Vector[(String, Int)]
  ): Vector[(String, Int)] = {
    val arguments = Vector("reset" -> 1) ++ writes.zipWithIndex.flatMap { case ((index, value), i) =>
      Vector(s"guard_$i" -> 1, s"index_$i" -> index, s"value_$i" -> value)
    } ++ extras
    require(arguments.map(_._1).distinct.size == arguments.size, "duplicate cycle argument")
    require(arguments.forall { case (_, width) => width > 0 && width <= 64 },
      "cycle operand width must be in 1..64")
    arguments
  }

  private[IntentionModel] def callbackOperands(operations: Vector[StorageOp]): Vector[(String, ValueId)] =
    operations.flatMap {
      case UpdateOp(id, _, guard, _, _) => Vector(s"function_guard_${id.value}" -> guard.value)
      case UpdateFieldOp(id, _, guard, _, _, _) => Vector(s"function_guard_${id.value}" -> guard.value)
      case CamWriteOp(id, _, guard, _, params, _, value, _) =>
        Vector(s"function_guard_${id.value}" -> guard.value) ++
          params.zipWithIndex.map { case (p, i) => s"function_parameter_${id.value}_$i" -> p.value } :+
          (s"function_value_${id.value}" -> value.value)
      case _ => Vector.empty
    }

  private[IntentionModel] def callbackGuards(operations: Vector[StorageOp]): Vector[String] = operations.collect {
    case op: UpdateOp => s"function_guard_${op.id.value}"
    case op: UpdateFieldOp => s"function_guard_${op.id.value}"
    case op: CamWriteOp => s"function_guard_${op.id.value}"
  }

  def writeSpecs(ir: StorageIR): Vector[(Int, Int, Int)] = ir.operations.collect {
    case WriteOp(id, _, _, _, _, _) => (id.value, 0, ir.entry.totalWidth)
    case WriteFieldOp(id, _, _, _, path, _, _) =>
      val (_, offset, width) = StorageLayout.field(ir.entry, path)
      (id.value, offset, width)
  }

  def cpp(models: Vector[StorageIR]): String = {
    cpp(models, StorageFunctionArtifacts.compile(models))
  }

  private[IntentionModel] def cpp(models: Vector[StorageIR], compiled: Vector[StorageCompiledFunction]): String = {
    require(models.map(_.id).distinct.size == models.size, "duplicate storage ID in executable")
    val ordered = models.sortBy(_.id.value)
    val functions = compiled.map(c => c.definition.id -> c).toMap
    val functionInclude = if (compiled.nonEmpty) "#include \"storage_functions.hpp\"" else ""
    def u(bits: BigInt): String = s"UINT64_C(0x${bits.toString(16)})"
    val storageModels = ordered.map { ir =>
      require(ir.entry.totalWidth <= 64, "DPI entry width must be at most 64 bits")
      require(ir.reset.synchronous && ir.reset.activeHigh, "DPI requires clock-sampled active-high reset semantics")
      val shape = (Vector(ir.entries) ++ ir.entry.leaves.map(_.width)).mkString(", ")
      s"""using Model_${ir.id.value} = intention::StorageModel<$shape>;
         |static std::array<Model_${ir.id.value}, 2> storage_${ir.id.value};""".stripMargin
    }.mkString("\n")
    val readFunctions = ordered.filter(_.operations.exists(_.isInstanceOf[ReadOp])).map { ir =>
      s"""extern "C" unsigned long long ${readName(ir.id)}(unsigned long long index, svBit epoch) {
         |  return storage_${ir.id.value}[epoch != 0].read(index);
         |}""".stripMargin
    }.mkString("\n")
    val readBatches = ordered.flatMap { ir =>
      val reads = ir.operations.collect {
        case op: ReadOp => op.index -> None
        case op: ReadFieldOp => op.index -> Some(op.fieldPath)
      }
      if (reads.isEmpty) None else {
        val types = ir.values.map(v => v.id -> v.tpe).toMap
        reads.foreach(r => require(StorageLayout.width(types(r._1.value)) <= 64, "index exceeds 64 bits"))
        val args = reads.indices.map(i =>
          s", unsigned long long index_$i, unsigned long long *value_$i").mkString
        val outputs = reads.zipWithIndex.map { case ((_, path), i) =>
          val method = path.map { p =>
            val (first, count) = StorageLayout.columns(ir.entry, p)
            s"readField<$first, $count>"
          }.getOrElse("read")
          s"*value_$i = storage_${ir.id.value}[epoch != 0].$method(index_$i);"
        }.mkString("\n")
        Some(s"""extern "C" void ${readBatchName(ir.id)}(svBit epoch$args) {
                |  $outputs
                |}""".stripMargin)
      }
    }.mkString("\n")
    val readFieldFunctions = ordered.flatMap { ir => ir.operations.collect {
      case op: ReadFieldOp =>
        val (first, count) = StorageLayout.columns(ir.entry, op.fieldPath)
        s"""extern "C" unsigned long long ${readFieldName(ir.id, op.id)}(unsigned long long index, svBit epoch) {
           |  return storage_${ir.id.value}[epoch != 0].readField<$first, $count>(index);
           |}""".stripMargin
    } }.mkString("\n")
    val cycleFunctions = ordered.map { ir =>
      val specs = writeSpecs(ir)
      val types = ir.values.map(v => v.id -> v.tpe).toMap
      def width(id: ValueId): Int = StorageLayout.width(types(id))
      val writeWidths = ir.operations.collect {
        case WriteOp(_, _, _, index, value, _) => width(index.value) -> width(value.value)
        case WriteFieldOp(_, _, _, index, _, value, _) => width(index.value) -> width(value.value)
      }
      val extras = callbackOperands(ir.operations).map { case (name, value) => name -> width(value) }
      val args = cycleArguments(writeWidths, extras).map { case (name, width) =>
        val tpe = if (width == 1) "svBit" else "unsigned long long"
        s", $tpe $name"
      }.mkString
      // Reset overrides ordered writes only for the explicitly initialized fields.
      val resetWrites = ir.initial match {
        case FieldInitialState(entries) => entries.zipWithIndex.flatMap { case (fields, index) =>
          fields.map { field =>
            val (_, offset, width) = StorageLayout.field(ir.entry, field.path)
            s"next.write<$offset, $width>(true, $index, ${u(field.value)});"
          }
        }
        case UnspecifiedInitialState => Vector.empty
      }
      val reset = if (resetWrites.isEmpty) "(void)reset;" else
        s"if (reset != 0) {\n${resetWrites.mkString("\n")}\n}"
      val writeIndices = specs.zipWithIndex.map { case ((id, offset, width), i) => id -> (i, offset, width) }.toMap
      val writes = ir.operations.flatMap {
        case op if writeIndices.contains(op.id.value) =>
          val (i, offset, width) = writeIndices(op.id.value)
          Some(s"next.write<$offset, $width>(guard_$i != 0, index_$i, value_$i);")
        case op: UpdateOp => Some(s"next.update(current, function_guard_${op.id.value} != 0, ${StorageFunctionCpp.callable(functions(op.transform))});")
        case op: UpdateFieldOp =>
          val (_, offset, width) = StorageLayout.field(ir.entry, op.fieldPath)
          val callback = StorageFunctionCpp.fieldCallable(op.transform, ir.entry, op.fieldPath)
          Some(s"next.updateField<$offset, $width>(current, function_guard_${op.id.value} != 0, $callback);")
        case op: CamWriteOp =>
          val (_, offset, width) = op.fieldPath.map(StorageLayout.field(ir.entry, _)).getOrElse((ir.entry.shape, 0, ir.entry.totalWidth))
          val params = op.params.indices.map(i => s", function_parameter_${op.id.value}_$i").mkString
          val name = StorageFunctionCpp.callable(functions(op.predicate))
          Some(s"next.camWrite<$offset, $width>(current, function_guard_${op.id.value} != 0, function_value_${op.id.value}, $name$params);")
        case _ => None
      }.mkString("\n")
      s"""extern "C" void ${cycleName(ir.id)}(svBit epoch$args) {
         |  auto &next = storage_${ir.id.value}[epoch == 0];
         |  const auto &current = storage_${ir.id.value}[epoch != 0];
         |  next = current;
         |  $writes
         |  $reset
         |}""".stripMargin
    }.mkString("\n")
    val extraReads = if (readFieldFunctions.isEmpty) "" else s"\n$readFieldFunctions"
    s"""// Generated from storage IR. Do not edit.
       |// Reset levels are sampled on each storage clock's rising edge.
       |#include "storage.hpp"
       |#include "svdpi.h"
       |$functionInclude
       |$storageModels
       |$readFunctions$extraReads
       |$readBatches
       |${ordered.map(ir => StorageFunctionQueries.cpp(ir)).mkString("\n")}
       |$cycleFunctions
       |""".stripMargin
  }

  def functionDefinitions(models: Vector[StorageIR]): Vector[StorageFunctionDef] = {
    models.flatMap(_.functions).groupBy(_.id).toVector.sortBy(_._1.value).map { case (_, definitions) =>
      require(definitions.distinct.size == 1, "conflicting global function ID")
      definitions.head
    }
  }

  def emit(models: Vector[StorageIR], directory: Path): Unit = {
    val compiled = StorageFunctionArtifacts.compile(models)
    val source = cpp(models, compiled)
    StorageFunctionArtifacts.emit(compiled, directory)
    Files.createDirectories(directory)
    val stale = Files.newDirectoryStream(directory, "storage-*.json")
    try {
      val keep = models.map(ir => s"storage-${ir.id.value}.json").toSet
      val iterator = stale.iterator()
      while (iterator.hasNext) {
        val file = iterator.next()
        if (!keep(file.getFileName.toString)) {
          val id = StorageIRJson.readId(new String(Files.readAllBytes(file), UTF_8))
          require(file.getFileName.toString == s"storage-${id.value}.json", "unexpected descriptor filename")
          Files.delete(file)
        }
      }
    } finally stale.close()
    models.foreach(ir => Files.write(directory.resolve(s"storage-${ir.id.value}.json"),
      StorageIRJson.encode(ir).getBytes(UTF_8)))
    Files.write(directory.resolve("storage_dpi.cpp"), source.getBytes(UTF_8))
  }
}

/** Validate generated artifacts or regenerate C++ from saved JSON descriptors. */
object StorageDescriptorMain {
  def main(args: Array[String]): Unit = {
    require(args.length == 2 && Set("--check", "--emit")(args(0)),
      "Usage: StorageDescriptorMain (--check|--emit) <generated-src-directory>")
    val directory = Paths.get(args(1))
    val stream = Files.newDirectoryStream(directory, "storage-*.json")
    val files = try stream.iterator().asScala.toVector.sortBy(_.getFileName.toString) finally stream.close()
    val decoded = files.map(file => file -> StorageIRJson.decode(new String(Files.readAllBytes(file), UTF_8)))
    decoded.foreach { case (file, model) =>
      require(file.getFileName.toString == s"storage-${model.id.value}.json", "descriptor filename/ID mismatch")
    }
    val models = decoded.map(_._2).sortBy(_.id.value)
    val source = directory.resolve("storage_dpi.cpp")
    if (args(0) == "--check") {
      val compiled = StorageFunctionArtifacts.compile(models)
      require(new String(Files.readAllBytes(source), UTF_8) == StorageDPIEmitter.cpp(models, compiled),
        "generated Storage DPI C++ is stale")
      StorageFunctionArtifacts.check(compiled, directory)
      println(s"Validated ${models.size} storage descriptors, generated DPI C++ and function artifacts")
    } else {
      StorageDPIEmitter.emit(models, directory)
      println(s"Generated DPI C++ from ${models.size} storage descriptors")
    }
  }
}

sealed trait StorageBackend
object StorageBackend {
  case object RTL extends StorageBackend
  /** Clock-sampled reset semantics; accepts Bool and AsyncReset source signals. */
  final case class CoSim(readBridge: StorageReadBridgeMode = StorageReadBridgeMode.PerRead) extends StorageBackend

  def parse(value: String): StorageBackend = value match {
    case "rtl" => RTL
    case "cosim" => CoSim()
    case _ => throw new IllegalArgumentException("Storage backend must be rtl or cosim")
  }
}

/** One option for all Storage declarations in an elaboration. */
final case class StorageBackendAnnotation(
  backend: StorageBackend,
  runtimeHeader: String = "src/test/scala/csrc/storage/storage.hpp"
) extends NoTargetAnnotation with Unserializable

object StorageBackendAnnotation extends HasShellOptions {
  val options = Seq(new ShellOption[String](
    longOption = "storage-backend",
    toAnnotationSeq = value => Seq(StorageBackendAnnotation(StorageBackend.parse(value))),
    helpText = "Select the backend for every Storage declaration (default: rtl)",
    helpValueName = Some("rtl|cosim")
  ))
}

object StorageModelStage {
  private val defaultRuntime = Paths.get("src/test/scala/csrc/storage/storage.hpp")

  /** Generate the same module source for either target. The stage owns the
    * backend scope, session, instance IDs and software artifact emission.
    */
  def emit(
    generator: () => RawModule,
    buildDirectory: Path,
    backend: StorageBackend = StorageBackend.RTL,
    runtimeHeader: Path = defaultRuntime
  ): Vector[StorageIR] = {
    val build = buildDirectory.toAbsolutePath.normalize()
    withBackend(StorageBackendAnnotation(backend, runtimeHeader.toString), build) { session =>
      (new top.XiangShanStage).execute(
        Array("--target", "systemverilog", "--target-dir", build.toString),
        Seq(ChiselGeneratorAnnotation(generator), FirtoolOption("--split-verilog"),
          FirtoolOption(s"-o=${build.resolve("rtl")}")))
      session.models
    }
  }

  private[IntentionModel] def artifacts(models: Vector[StorageIR], build: Path, runtimeHeader: Path): Unit = {
    val generated = build.resolve("generated-src")
    StorageDPIEmitter.emit(models, generated)
    Files.copy(runtimeHeader, generated.resolve("storage.hpp"), StandardCopyOption.REPLACE_EXISTING)
  }

  /** Called around the complete stage pipeline so conversion seals the same
    * session that allocated all nested storage instances.
    */
  def withBackend[A](option: StorageBackendAnnotation, build: Path)(generate: StorageIRSession => A): A = {
    val session = new StorageIRSession
    val implementation = option.backend match {
      case StorageBackend.RTL => Storage.RTL
      case StorageBackend.CoSim(readBridge) =>
        require(Files.isRegularFile(Paths.get(option.runtimeHeader)),
          s"Storage runtime header is missing: ${option.runtimeHeader}")
        new Storage.Backend {
          def apply[T <: Data](gen: T, entries: Int, initial: Option[Seq[T]]): Storage[T] =
            new ModelStorage(gen, entries, initial, readBridge)(session)
        }
    }
    val result = Storage.withBackend(implementation)(generate(session))
    if (option.backend != StorageBackend.RTL) artifacts(session.models, build, Paths.get(option.runtimeHeader))
    result
  }
}
