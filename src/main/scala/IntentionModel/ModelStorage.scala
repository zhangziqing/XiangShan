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
import java.nio.file.{Files, Path, Paths}
import scala.collection.immutable.ListMap
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters._
import utils.QueueModel.{FieldOf, IntentionCallback, Storage, IntentionFunctionCapture}

/** Software implementation selected by the generation scope for Storage calls.
  * Bool and AsyncReset inputs are both sampled at the storage clock's rising edge.
  * Cycle correspondence starts after initialization reset has covered a rising
  * edge of every storage clock, including gated clocks. Reset-time transactions
  * and asynchronous pulses between edges are outside this model's contract.
  * Direct construction remains available for explicit backend verification.
  */
class ModelStorage[T <: Data](
  gen: T, entries: Int, initContents: Option[Seq[T]] = None,
  readBridge: IntentionReadBridgeMode = IntentionReadBridgeMode.PerRead
)(
  implicit session: IntentionIRSession
) extends Storage[T](entries) {
  private val owner = Module.currentModule match {
    case Some(module: IntentionCallback) => module
    case _ => throw new IllegalArgumentException("ModelStorage requires an IntentionCallback module")
  }
  private val clock = Module.clock
  private val reset = Module.reset
  require(entries > 0, "Storage capacity must be positive")
  private val layout = EntryLayout.fromData(gen)
  private val initial: InitialState = initContents match {
    case None => UnspecifiedInitialState
    case Some(values) =>
      require(values.size == entries, "initial contents must describe every entry")
      chisel3.IntentionLiteral.initial(values, layout)
  }
  private val builder = new IntentionIRBuilder(session.allocate(), entries, layout, initial)
  private val wires = ArrayBuffer.empty[UInt]
  private val reads = ArrayBuffer.empty[IntentionReadBridge]
  private val functionQueries = ArrayBuffer.empty[IntentionFunctionQueryBridge]
  private val batchReads = ArrayBuffer.empty[(ValueId, UInt)]
  private val connections = ArrayBuffer.empty[(Data, Data)]
  private val constants = ArrayBuffer.empty[(UInt, BigInt)]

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
  private def capture(data: UInt, width: Int, tpe: IntentionType, guarded: Boolean = false): ValueId = {
    val wire = Wire(UInt(width.W))
    // Capture the expression independently of the caller's when/switch scope.
    // Registers consuming a query may sample it even when that scope is inactive.
    if (guarded) wire := data
    else data.litOption match {
      case Some(value) => constants += wire -> value
      case None => connections += wire -> data
    }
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
      case IntentionReadBridgeMode.PerRead =>
        val bridge = Module(new IntentionReadBridge(width, builder.id, builder.nextOp, path.nonEmpty))
        connections += bridge.io.index -> builder.data(capturedIndex)
        reads += bridge
        bridge.io.value
      case IntentionReadBridgeMode.PerStorage =>
        val result = Wire(UInt(width.W))
        wires += result
        batchReads += capturedIndex -> result
        result
    }
    builder.read(capturedIndex, value, path, location)
    value.asTypeOf(prototype).readOnly
  }
  override final def read(index: Int): T = {
    require(index >= 0 && index < entries, "static storage index is out of range")
    query(index.U, gen, None, source)
  }
  override final def read(index: UInt): T = query(index, gen, None, source)

  override final def readField[D <: Data](index: Int, field: FieldOf[T, D]): D = {
    require(index >= 0 && index < entries, "static storage index is out of range")
    readField(index.U, field)
  }
  override final def readField[D <: Data](index: UInt, field: FieldOf[T, D]): D =
    query(index, field.select(gen.cloneType), Some(EntryLayout.path(field.path)), source)

  private def recordWrite[D <: Data](
    index: UInt, prototype: D, content: D, path: Option[Vector[FieldStep]], location: SourceLoc
  ): Unit = {
    context()
    val guard = capture(when.cond.asUInt, 1, UIntType(1))
    val capturedIndex = address(index)
    val normalized = Wire(prototype.cloneType)
    normalized := content
    val tpe = path.map(EntryLayout.field(layout, _)._1).getOrElse(layout.`type`)
    val value = capture(normalized.asUInt, EntryLayout.width(tpe), tpe, guarded = true)
    builder.write(guard, capturedIndex, value, path, location)
  }
  override final def write(index: UInt, content: T): Unit =
    recordWrite(index, gen, content, None, source)
  override final def writeField[D <: Data](index: UInt, field: FieldOf[T, D], content: D): Unit =
    recordWrite(index, field.select(gen.cloneType), content, Some(EntryLayout.path(field.path)), source)

  private def predicate[P](
    f: (T, P) => Bool, param: P, location: SourceLoc
  ): (FunctionId, Vector[ValueId]) = {
    def capturePredicate(inputs: Vector[Data])(rebuild: Vector[Data] => P): (FunctionId, Vector[ValueId]) = {
      val (fid, _) = builder.function(() => gen.cloneType, inputs.map(data => () => data.cloneType),
        (entry: T, args: Vector[Data]) => f(entry, rebuild(args)), None, location)
      val values = inputs.map { data =>
        val paramLayout = EntryLayout.fromData(data)
        capture(data.asUInt, paramLayout.width, paramLayout.`type`)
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
    function: FunctionId, params: Vector[ValueId], types: Vector[IntentionType],
    enabled: Option[ValueId] = None, checkOverflow: Boolean = false
  ): Vector[UInt] = {
    val bridge = Module(new IntentionFunctionQueryBridge(builder.id, builder.nextOp, function,
      params.map(builder.data(_).getWidth), types.map(EntryLayout.width), checkOverflow))
    functionQueries += bridge
    // Use the caller's clock, reset and when scope, just like RegStorage.camRead.
    if (checkOverflow) chisel3.assert(!bridge.io.overflow, "camRead hit count exceeds maxHits")
    val active = enabled.getOrElse(capture(true.B.asUInt, 1, UIntType(1)))
    connections += bridge.io.active -> builder.data(active)
    params.zipWithIndex.foreach { case (value, i) => connections += bridge.io.parameter(i) -> builder.data(value) }
    types.indices.map(bridge.io.value).toVector
  }
  private def capturedFunction[D <: Data, R <: Data](
    input: D, captured: IntentionFunctionCapture[D, R], normalize: Option[() => R], location: SourceLoc
  ): (FunctionId, Vector[ValueId], R) = {
    val (fid, prototype) = builder.function(() => input.cloneType,
      captured.inputs.map(data => () => data.cloneType), captured.body, normalize, location)
    val params = captured.inputs.map { data =>
      val layout = EntryLayout.fromData(data)
      capture(data.asUInt, layout.width, layout.`type`)
    }
    (fid, params, prototype)
  }
  override final def updateCaptured(f: T => T, captured: => IntentionFunctionCapture[T, T]): Unit = {
    context()
    val location = source
    val guard = capture(when.cond.asUInt, 1, UIntType(1))
    val (fid, params, _) = capturedFunction(gen, captured, Some(() => gen.cloneType), location)
    builder.update(guard, fid, params, location)
  }
  override final def updateFieldCaptured[D <: Data](
    field: FieldOf[T, D], f: D => D, captured: => IntentionFunctionCapture[D, D]
  ): Unit = {
    context()
    val location = source
    val guard = capture(when.cond.asUInt, 1, UIntType(1))
    val input = field.select(gen.cloneType)
    val (fid, params, _) = capturedFunction(input, captured, Some(() => input.cloneType), location)
    builder.update(guard, fid, params, location, Some(EntryLayout.path(field.path)))
  }
  override final def foreachCaptured[A <: Data](f: T => A, captured: => IntentionFunctionCapture[T, A]): Seq[A] = {
    context()
    val location = source
    val (fid, params, prototype) = capturedFunction(gen, captured, None, location)
    val tpe = EntryLayout.fromData(prototype).`type`
    val results = queryFunction(fid, params, Vector.fill(entries)(tpe))
    builder.foreach(fid, params, results.map(x => x: Data), tpe, location)
    results.map(_.asTypeOf(prototype).readOnly)
  }
  override final def foreachFieldCaptured[D <: Data, A <: Data](
    field: FieldOf[T, D], f: D => A, captured: => IntentionFunctionCapture[D, A]
  ): Seq[A] = {
    context()
    val location = source
    val (fid, params, prototype) = capturedFunction(field.select(gen.cloneType), captured, None, location)
    val tpe = EntryLayout.fromData(prototype).`type`
    val results = queryFunction(fid, params, Vector.fill(entries)(tpe))
    builder.foreach(fid, params, results.map(x => x: Data), tpe, location, Some(EntryLayout.path(field.path)))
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
        Vector.fill(n)(Vector(layout.`type`, UIntType(1))).flatten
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
    val tpe = path.map(EntryLayout.field(layout, _)._1).getOrElse(layout.`type`)
    val value = capture(normalized.asUInt, EntryLayout.width(tpe), tpe, guarded = true)
    builder.camWrite(fid, guard, params, path, value, location)
  }
  override final def camWrite[P](f: (T, P) => Bool, param: P, content: T): Unit =
    recordCamWrite(f, param, gen, content, None, source)
  override final def camWrite[P, D <: Data](f: (T, P) => Bool, param: P, field: FieldOf[T, D], content: D): Unit =
    recordCamWrite(f, param, field.select(gen.cloneType), content, Some(EntryLayout.path(field.path)), source)

  owner.registerIntentionCallback(() => {
    val ports = builder.writes
    val widths = ports.map(port => builder.data(port.index).getWidth -> builder.data(port.value).getWidth)
    val callbackInputs = IntentionDPIEmitter.callbackOperands(builder.operations)
    val extraWidths = callbackInputs.map { case (name, value) => name -> builder.data(value).getWidth }
    val cycle = Module(new IntentionCycleBridge(builder.id, widths, initial != UnspecifiedInitialState,
      extraWidths, IntentionDPIEmitter.callbackGuards(builder.operations)))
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
      val batch = Module(new IntentionReadBatchBridge(
        batchReads.map(_._2.getWidth).toVector, builder.id))
      connections += batch.io.epoch -> cycle.io.epoch
      batchReads.zipWithIndex.foreach { case ((index, result), i) =>
        connections ++= Seq(batch.io.index(i) -> builder.data(index), result -> batch.io.value(i))
      }
    }
    builder.closeCapture()
    annotate(new ChiselAnnotation {
      def toFirrtl: Annotation = IntentionWiringAnnotation(owner.name,
        wires.map(_.toTarget.ref).toVector, (reads.map(_.instanceName) ++ functionQueries.map(_.instanceName)).toVector,
        reads.map(_.io.index.toRelativeTarget(Some(owner))).toVector,
        constants.map { case (sink, value) => sink.toRelativeTarget(Some(owner)) -> value }.toVector,
        connections.map { case (sink, src) =>
          sink.toRelativeTarget(Some(owner)) -> src.toRelativeTarget(Some(owner))
        }.toVector)
    })
    annotate(new ChiselAnnotation {
      def toFirrtl: Annotation = IntentionPendingIRAnnotation(() => {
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

sealed trait IntentionReadBridgeMode
object IntentionReadBridgeMode {
  case object PerRead extends IntentionReadBridgeMode
  case object PerStorage extends IntentionReadBridgeMode
}

/** One pure current-state query per source read, independent of entry count. */
class IntentionReadBridge(width: Int, storageId: IntentionId, opId: OpId, field: Boolean = false)
  extends BlackBox with HasBlackBoxInline {
  require(width > 0, "DPI read width must be positive")
  private val bridge = IntentionFunctionCompiler.bridge(ujson.Obj(
    "kind" -> (if (field) "read_field" else "read"),
    "storage" -> storageId.value, "op" -> opId.value, "width" -> width))
  override def desiredName: String = bridge.name
  val io = IO(new Bundle {
    val epoch = Input(Bool())
    val index = Input(UInt(64.W))
    val value = Output(UInt(width.W))
  })
  setInline(s"$desiredName.sv", bridge.source)
}

private[IntentionModel] class IntentionReadBatchIO(widths: Vector[Int]) extends Record {
  val elements = ListMap((Seq("epoch" -> Input(Bool())) ++ widths.indices.flatMap(i => Seq(
    s"index_$i" -> Input(UInt(64.W)), s"value_$i" -> Output(UInt(widths(i).W))
  ))): _*)
  def epoch: Bool = elements("epoch").asInstanceOf[Bool]
  def index(i: Int): UInt = elements(s"index_$i").asInstanceOf[UInt]
  def value(i: Int): UInt = elements(s"value_$i").asInstanceOf[UInt]
}

/** All read sites share one query boundary. Any address change refreshes every port. */
private[IntentionModel] class IntentionReadBatchBridge(widths: Vector[Int], storageId: IntentionId)
  extends BlackBox with HasBlackBoxInline {
  require(widths.nonEmpty && widths.forall(_ > 0), "DPI read widths must be positive")
  private val bridge = IntentionFunctionCompiler.bridge(ujson.Obj(
    "kind" -> "batch", "storage" -> storageId.value, "count" -> widths.size,
    "results" -> ujson.Arr.from(widths)))
  override def desiredName: String = bridge.name
  val io = IO(new IntentionReadBatchIO(widths))
  setInline(s"$desiredName.sv", bridge.source)
}

class IntentionCycleIO(widths: Vector[(Int, Int)], extras: Vector[(String, Int)] = Vector.empty) extends Record {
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
class IntentionCycleBridge(
  storageId: IntentionId, widths: Vector[(Int, Int)], initialized: Boolean,
  extras: Vector[(String, Int)] = Vector.empty, extraGuards: Vector[String] = Vector.empty
)
  extends BlackBox with HasBlackBoxInline {
  private val arguments = IntentionDPIEmitter.cyclePins(widths, extras)
  private val guards = (if (initialized) Vector("reset") else Vector.empty) ++
    widths.indices.map(i => s"guard_$i") ++ extraGuards
  private val bridge = IntentionFunctionCompiler.bridge(ujson.Obj(
    "kind" -> "cycle", "storage" -> storageId.value,
    "ports" -> ujson.Arr.from(arguments.map { case (name, width) => ujson.Obj("name" -> name, "width" -> width) }),
    "guards" -> ujson.Arr.from(guards)))
  override def desiredName: String = bridge.name
  val io = IO(new IntentionCycleIO(widths, extras))
  setInline(s"$desiredName.sv", bridge.source)
}

/** Bind captured source operands and submit sealed descriptors to CIRCT. */
object IntentionDPIEmitter {

  /** Declare named logical pins; CIRCT prepares the positional DPI signature. */
  private[IntentionModel] def cyclePins(
    writes: Vector[(Int, Int)], extras: Vector[(String, Int)]
  ): Vector[(String, Int)] = {
    val arguments = Vector("reset" -> 1) ++ writes.zipWithIndex.flatMap { case ((index, value), i) =>
      Vector(s"guard_$i" -> 1, s"index_$i" -> index, s"value_$i" -> value)
    } ++ extras
    require(arguments.map(_._1).distinct.size == arguments.size, "duplicate cycle argument")
    require(arguments.forall { case (_, width) => width > 0 },
      "cycle operand width must be positive")
    arguments
  }

  private[IntentionModel] def callbackOperands(operations: Vector[IntentionOperation]): Vector[(String, ValueId)] =
    operations.flatMap {
      case UpdateOp(id, _, guard, _, params, _) =>
        Vector(s"function_guard_${id.value}" -> guard.value) ++
          params.zipWithIndex.map { case (p, i) => s"function_parameter_${id.value}_$i" -> p.value }
      case UpdateFieldOp(id, _, guard, _, _, params, _) =>
        Vector(s"function_guard_${id.value}" -> guard.value) ++
          params.zipWithIndex.map { case (p, i) => s"function_parameter_${id.value}_$i" -> p.value }
      case CamWriteOp(id, _, guard, _, params, _, value, _) =>
        Vector(s"function_guard_${id.value}" -> guard.value) ++
          params.zipWithIndex.map { case (p, i) => s"function_parameter_${id.value}_$i" -> p.value } :+
          (s"function_value_${id.value}" -> value.value)
      case _ => Vector.empty
    }

  private[IntentionModel] def callbackGuards(operations: Vector[IntentionOperation]): Vector[String] = operations.collect {
    case op: UpdateOp => s"function_guard_${op.id.value}"
    case op: UpdateFieldOp => s"function_guard_${op.id.value}"
    case op: CamWriteOp => s"function_guard_${op.id.value}"
  }

  def cpp(models: Vector[IntentionIR]): String =
    IntentionFunctionArtifacts.compile(models).files.toMap.apply("storage_dpi.cpp")

  def emit(models: Vector[IntentionIR], directory: Path): Unit =
    IntentionFunctionArtifacts.emit(IntentionFunctionArtifacts.compile(models), directory)
}

/** Validate generated artifacts or regenerate C++ from saved JSON descriptors. */
object IntentionDescriptorMain {
  def main(args: Array[String]): Unit = {
    require(args.length == 2 && Set("--check", "--emit")(args(0)),
      "Usage: IntentionDescriptorMain (--check|--emit) <generated-src-directory>")
    val directory = Paths.get(args(1))
    val stream = Files.newDirectoryStream(directory, "storage-*.json")
    val files = try stream.iterator().asScala.toVector.sortBy(_.getFileName.toString) finally stream.close()
    val descriptors = files.map { file =>
      val text = new String(Files.readAllBytes(file), UTF_8)
      val id = IntentionIRJson.readId(text)
      require(file.getFileName.toString == s"storage-${id.value}.json", "descriptor filename/ID mismatch")
      ujson.read(text)
    }
    val compiled = IntentionFunctionArtifacts.compileDescriptors(ujson.Arr.from(descriptors))
    if (args(0) == "--check") IntentionFunctionArtifacts.check(compiled, directory)
    else IntentionFunctionArtifacts.emit(compiled, directory)
    println(s"${if (args(0) == "--check") "Validated" else "Generated"} CIRCT artifacts for ${descriptors.size} storages")
  }
}

/** Compatibility entry point for saved descriptor artifacts. */
object StorageDescriptorMain {
  def main(args: Array[String]): Unit = IntentionDescriptorMain.main(args)
}

sealed trait IntentionBackend
object IntentionBackend {
  case object RTL extends IntentionBackend
  /** Clock-sampled reset semantics; accepts Bool and AsyncReset source signals. */
  final case class CoSim(readBridge: IntentionReadBridgeMode = IntentionReadBridgeMode.PerRead) extends IntentionBackend

  def parse(value: String): IntentionBackend = value match {
    case "rtl" => RTL
    case "cosim" => CoSim()
    case _ => throw new IllegalArgumentException("Storage backend must be rtl or cosim")
  }
}

/** One option for all Storage declarations in an elaboration. */
final case class IntentionBackendAnnotation(
  backend: IntentionBackend
) extends NoTargetAnnotation with Unserializable

object IntentionBackendAnnotation extends HasShellOptions {
  val options = Seq(new ShellOption[String](
    longOption = "storage-backend",
    toAnnotationSeq = value => Seq(IntentionBackendAnnotation(IntentionBackend.parse(value))),
    helpText = "Select the backend for every Storage declaration (default: rtl)",
    helpValueName = Some("rtl|cosim")
  ))
}

object IntentionModelStage {
  /** Generate the same module source for either target. The stage owns the
    * backend scope, session, instance IDs and software artifact emission.
    */
  def emit(
    generator: () => RawModule,
    buildDirectory: Path,
    backend: IntentionBackend = IntentionBackend.RTL
  ): Vector[IntentionIR] = {
    val build = buildDirectory.toAbsolutePath.normalize()
    withBackend(IntentionBackendAnnotation(backend), build) { session =>
      (new top.XiangShanStage).execute(
        Array("--target", "systemverilog", "--target-dir", build.toString),
        Seq(ChiselGeneratorAnnotation(generator), FirtoolOption("--split-verilog"),
          FirtoolOption(s"-o=${build.resolve("rtl")}")))
      session.models
    }
  }

  private[IntentionModel] def artifacts(models: Vector[IntentionIR], build: Path): Unit = {
    val generated = build.resolve("generated-src")
    IntentionDPIEmitter.emit(models, generated)
  }

  /** Called around the complete stage pipeline so conversion seals the same
    * session that allocated all nested storage instances.
    */
  def withBackend[A](option: IntentionBackendAnnotation, build: Path)(generate: IntentionIRSession => A): A = {
    val session = new IntentionIRSession
    val implementation = option.backend match {
      case IntentionBackend.RTL => Storage.RTL
      case IntentionBackend.CoSim(readBridge) =>
        new Storage.Backend {
          def apply[T <: Data](gen: T, entries: Int, initial: Option[Seq[T]]): Storage[T] =
            new ModelStorage(gen, entries, initial, readBridge)(session)
        }
    }
    val result = Storage.withBackend(implementation)(generate(session))
    if (option.backend != IntentionBackend.RTL) artifacts(session.models, build)
    result
  }
}
