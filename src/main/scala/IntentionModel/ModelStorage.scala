// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3.Data._
import chisel3._
import chisel3.experimental.{annotate, ChiselAnnotation, ChiselMultiAnnotation}
import circt.stage.FirtoolOption
import firrtl.AnnotationSeq
import firrtl.annotations.Annotation
import firrtl.options.{HasShellOptions, ShellOption}
import java.nio.file.Path
import scala.collection.mutable.ArrayBuffer
import utils.QueueModel.{FieldOf, Storage, IntentionFunctionCapture}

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
  implicit session: IntentionSession
) extends Storage[T](entries) {
  private val owner = Module.currentModule match {
    case Some(module: Module) => module
    case _ => throw new IllegalArgumentException("ModelStorage requires a clocked Module")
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
  private val builder = new StorageIRBuilder(session.allocate(), entries, layout, initial)
  private val wires = ArrayBuffer.empty[UInt]
  StorageBackend.firtoolOptions(readBridge).foreach(session.addFirtoolOption)

  private def source: SourceLoc = SourceLoc.capture(Set("ModelStorage.scala"))
  private def context(): Unit = {
    require(Module.currentModule.contains(owner), "ModelStorage operations must remain in their owning module")
    require(Module.clock eq clock, "ModelStorage does not support per-operation clock overrides")
    require(Module.reset eq reset, "ModelStorage does not support per-operation reset overrides")
  }
  private def capture(data: UInt, width: Int, tpe: IntentionType): ValueId = {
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
    val value = Wire(UInt(width.W))
    wires += value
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
    val value = capture(normalized.asUInt, EntryLayout.width(tpe), tpe)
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
  private def queryResults(
    types: Vector[IntentionType], checkOverflow: Boolean = false
  ): Vector[UInt] = {
    val results = types.map { tpe =>
      val result = Wire(UInt(EntryLayout.width(tpe).W))
      wires += result
      result
    }
    if (checkOverflow) {
      val overflow = Wire(UInt(1.W))
      wires += overflow
      val op = builder.nextOp.value
      annotate(new ChiselAnnotation {
        def toFirrtl = IntentionOverflowAnnotation(overflow.toAbsoluteTarget, builder.id.value, op)
      })
      chisel3.assert(!overflow.asBool, "camRead hit count exceeds maxHits")
    }
    results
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
    val results = queryResults(Vector.fill(entries)(tpe))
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
    val results = queryResults(Vector.fill(entries)(tpe))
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
    val results = queryResults(types, checkOverflow = query.isInstanceOf[ReadMatches])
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
    val value = capture(normalized.asUInt, EntryLayout.width(tpe), tpe)
    builder.camWrite(fid, guard, params, path, value, location)
  }
  override final def camWrite[P](f: (T, P) => Bool, param: P, content: T): Unit =
    recordCamWrite(f, param, gen, content, None, source)
  override final def camWrite[P, D <: Data](f: (T, P) => Bool, param: P, field: FieldOf[T, D], content: D): Unit =
    recordCamWrite(f, param, field.select(gen.cloneType), content, Some(EntryLayout.path(field.path)), source)

  annotate(new ChiselMultiAnnotation {
    def toFirrtl: Seq[Annotation] = {
      builder.closeCapture()
      val wiring =
        if (wires.nonEmpty)
          Seq(IntentionWiringAnnotation(owner.name, wires.map(_.toTarget.ref).toVector, Some(session)))
        else Seq.empty
      val pending = IntentionPendingCaptureAnnotation(session, () => {
        val ir = builder.seal(
          owner.toAbsoluteTarget.serialize,
          SignalRef(clock.toAbsoluteTarget.serialize, UIntType(1)),
          ResetSpec(
            SignalRef(reset.toAbsoluteTarget.serialize, UIntType(1)),
            synchronous = true,
            activeHigh = true
          ),
          data => SignalRef(data.toAbsoluteTarget.serialize, UIntType(data.getWidth)),
          session.functions
        )
        session.record(ir)
      })
      wiring :+ pending
    }
  })
}

sealed trait StorageReadBridgeMode
object StorageReadBridgeMode {
  case object PerRead extends StorageReadBridgeMode
  case object PerStorage extends StorageReadBridgeMode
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

  private[IntentionModel] def firtoolOptions(mode: StorageReadBridgeMode): Seq[FirtoolOption] =
    (if (mode == StorageReadBridgeMode.PerStorage) Seq(FirtoolOption("--intention-batch-reads")) else Seq.empty) ++
      (if (sys.env.get("INTENTION_STORAGE_BITMAPS").contains("0")) Seq(FirtoolOption("--cpp-disable-filter")) else Seq.empty)
}

/** One option for all Storage declarations in an elaboration. */
final case class StorageBackendAnnotation(
  backend: StorageBackend
) extends IntentionSessionScopeAnnotation {
  override def domainKey: String = "storage"

  override def enablesCompilation: Boolean = backend != StorageBackend.RTL

  override def firtoolOptions: Seq[FirtoolOption] = backend match {
    case StorageBackend.RTL => Seq.empty
    case StorageBackend.CoSim(mode) => StorageBackend.firtoolOptions(mode)
  }

  override def withScope[A](session: IntentionSession)(body: => A): A = {
    val implementation = backend match {
      case StorageBackend.RTL => Storage.RTL
      case StorageBackend.CoSim(readBridge) =>
        new Storage.Backend {
          def apply[T <: Data](gen: T, entries: Int, initial: Option[Seq[T]]): Storage[T] =
            new ModelStorage(gen, entries, initial, readBridge)(session)
        }
    }
    Storage.withBackend(implementation)(body)
  }
}

object StorageBackendAnnotation extends HasShellOptions {
  val options = Seq(new ShellOption[String](
    longOption = "storage-backend",
    toAnnotationSeq = value => Seq(StorageBackendAnnotation(StorageBackend.parse(value))),
    helpText = "Select the backend for every Storage declaration (default: rtl)",
    helpValueName = Some("rtl|cosim")
  ))
}

object StorageModelStage {
  /** Run the stage with the selected Storage backend; firtool emits the C++ artifacts. */
  def emit(
    generator: () => RawModule,
    buildDirectory: Path,
    backend: StorageBackend = StorageBackend.RTL,
    extraAnnotations: AnnotationSeq = Seq.empty
  ): Vector[StorageIR] =
    IntentionStage.emit(
      generator,
      buildDirectory,
      scopes = Seq(StorageBackendAnnotation(backend)),
      extraAnnotations = extraAnnotations
    ).collect { case ir: StorageIR => ir }
}
