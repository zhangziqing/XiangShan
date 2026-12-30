// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3._
import firrtl.annotations.{ReferenceTarget, SingleTargetAnnotation}
import java.nio.file.Path
import scala.collection.mutable.ArrayBuffer
import utils.QueueModel.FieldOf

final case class OpId(value: Int)
final case class ValueId(value: Int)

sealed trait FieldStep
final case class BundleField(name: String) extends FieldStep
final case class VecElement(index: Int) extends FieldStep
final case class EntryField(path: Vector[FieldStep], `type`: IntentionType, offset: Int, width: Int) {
  def signed: Boolean = `type`.isInstanceOf[SIntType]
}
final case class EntryLayout(
  `type`: IntentionType,
  width: Int,
  fields: Vector[EntryField],
  packing: String
)

sealed trait ValueBinding
final case class SignalValue(signal: SignalRef) extends ValueBinding
final case class ConstantValue(bits: BigInt) extends ValueBinding
final case class ReadResultValue(op: OpId, signal: SignalRef) extends ValueBinding
final case class IntentionValue(id: ValueId, tpe: IntentionType, binding: ValueBinding)
final case class Operand(value: ValueId)
sealed trait InitialState
case object UnspecifiedInitialState extends InitialState
/** Reset values are unsigned bit patterns at the selected scalar field's width. */
final case class FieldInitialValue(path: Vector[FieldStep], value: BigInt)
/** Omitted fields receive no reset assignment and retain their normal write behavior. */
final case class FieldInitialState(fields: Vector[Vector[FieldInitialValue]]) extends InitialState

sealed trait IntentionOperation { def id: OpId; def ordinal: Int; def source: SourceLoc }
final case class ReadOp(
  id: OpId, ordinal: Int, index: Operand, result: ValueId, source: SourceLoc
) extends IntentionOperation
final case class ReadFieldOp(
  id: OpId, ordinal: Int, index: Operand, fieldPath: Vector[FieldStep],
  result: ValueId, source: SourceLoc
) extends IntentionOperation
final case class WriteOp(
  id: OpId, ordinal: Int, guard: Operand, index: Operand, value: Operand, source: SourceLoc
) extends IntentionOperation
final case class WriteFieldOp(
  id: OpId, ordinal: Int, guard: Operand, index: Operand,
  fieldPath: Vector[FieldStep], value: Operand, source: SourceLoc
) extends IntentionOperation

sealed trait CamQuery
case object AnyMatch extends CamQuery
case object HitVector extends CamQuery
case object HitIndices extends CamQuery
final case class ReadMatches(maxHits: Int) extends CamQuery
final case class CamQueryOp(
  id: OpId, ordinal: Int, query: CamQuery, predicate: FunctionId,
  params: Vector[Operand], results: Vector[ValueId], source: SourceLoc,
  enabled: Option[Operand] = None
) extends IntentionOperation
final case class CamWriteOp(
  id: OpId, ordinal: Int, guard: Operand, predicate: FunctionId,
  params: Vector[Operand], fieldPath: Option[Vector[FieldStep]], value: Operand, source: SourceLoc
) extends IntentionOperation
final case class UpdateOp(
  id: OpId, ordinal: Int, guard: Operand, transform: FunctionId, params: Vector[Operand], source: SourceLoc
) extends IntentionOperation
final case class ForeachOp(
  id: OpId, ordinal: Int, transform: FunctionId, params: Vector[Operand], results: Vector[ValueId], source: SourceLoc
) extends IntentionOperation
final case class UpdateFieldOp(
  id: OpId, ordinal: Int, guard: Operand, fieldPath: Vector[FieldStep],
  transform: FunctionId, params: Vector[Operand], source: SourceLoc
) extends IntentionOperation
final case class ForeachFieldOp(
  id: OpId, ordinal: Int, fieldPath: Vector[FieldStep], transform: FunctionId,
  params: Vector[Operand], results: Vector[ValueId], source: SourceLoc
) extends IntentionOperation

/** Immutable boundary IR: no Chisel objects, callbacks, or runtime state. */
final case class IntentionIR(
  id: IntentionId,
  instancePath: Option[String],
  entries: Int,
  entry: EntryLayout,
  clock: SignalRef,
  reset: ResetSpec,
  initial: InitialState,
  values: Vector[IntentionValue],
  operations: Vector[IntentionOperation],
  functions: Vector[IntentionFunction] = Vector.empty
) extends CapturedIntention {
  override def validateForExport(): Unit = IntentionIR.validateForExport(this)
  override def encodeMLIR(sourceDirectory: Path): String = IntentionIRMLIR.encodeOne(this, sourceDirectory)
}

object IntentionIR {
  /** Check the serializer invariants that the emitted MLIR cannot carry. */
  def validateForExport(ir: IntentionIR): Unit = {
    require(ir.entry == EntryLayout.get(ir.entry.`type`), "inconsistent entry layout or packing")
    val values = ir.values.map(v => v.id -> v).toMap
    val resultOwners = scala.collection.mutable.Map.empty[ValueId, OpId]
    def recordResults(owner: OpId, ids: Vector[ValueId]): Unit = ids.foreach { id =>
      require(values.contains(id), s"unresolved value $id")
      resultOwners(id) = owner
    }
    ir.operations.foreach {
      case ReadOp(owner, _, _, result, _) => recordResults(owner, Vector(result))
      case ReadFieldOp(owner, _, _, _, result, _) => recordResults(owner, Vector(result))
      case CamQueryOp(owner, _, _, _, _, results, _, _) => recordResults(owner, results)
      case ForeachFieldOp(owner, _, _, _, _, results, _) => recordResults(owner, results)
      case ForeachOp(owner, _, _, _, results, _) => recordResults(owner, results)
      case _ => ()
    }
    ir.values.foreach {
      case IntentionValue(id, _, ReadResultValue(op, _)) =>
        require(resultOwners.get(id).contains(op), "orphaned or mismatched result anchor")
      case _ => ()
    }
  }
}

object EntryLayout {
  val Packing = "chisel-asUInt-lsb-first-v1"

  def width(tpe: IntentionType): Int = IntentionType.width(tpe)

  def get(shape: IntentionType): EntryLayout = {
    def flatten(tpe: IntentionType, path: Vector[FieldStep], offset: Int): Vector[EntryField] = tpe match {
      case UIntType(w) => Vector(EntryField(path, UIntType(w), offset, w))
      case SIntType(w) => Vector(EntryField(path, SIntType(w), offset, w))
      case BundleType(fields) =>
        var next = offset
        fields.flatMap { case (name, child) =>
          val leaves = flatten(child, path :+ BundleField(name), next)
          next = Math.addExact(next, width(child))
          leaves
        }
      case VecType(size, child) =>
        (0 until size).toVector.flatMap(i => flatten(child, path :+ VecElement(i),
          Math.addExact(offset, Math.multiplyExact(i, width(child)))))
    }
    val total = width(shape)
    EntryLayout(shape, total, flatten(shape, Vector.empty, 0), Packing)
  }

  def fromData(data: Data): EntryLayout = get(IntentionType.fromData(data))

  /** Resolve a static member, including aggregate members, at generation time. */
  def field(layout: EntryLayout, path: Vector[FieldStep]): (IntentionType, Int, Int) = {
    val (selected, offset) = path.foldLeft((layout.`type`, 0)) {
      case ((BundleType(fields), base), BundleField(name)) =>
        val index = fields.indexWhere(_._1 == name)
        require(index >= 0, s"unknown bundle field: $name")
        val preceding = fields.take(index).foldLeft(0)((n, f) => Math.addExact(n, width(f._2)))
        (fields(index)._2, Math.addExact(base, preceding))
      case ((VecType(size, child), base), VecElement(index)) =>
        require(index >= 0 && index < size, "vector field index out of range")
        (child, Math.addExact(base, Math.multiplyExact(index, width(child))))
      case _ => throw new IllegalArgumentException("field path does not match entry layout")
    }
    (selected, offset, width(selected))
  }

  def path(steps: Vector[FieldOf.Step]): Vector[FieldStep] = steps.map {
    case FieldOf.Field(name) => BundleField(name)
    case FieldOf.Index(index) => VecElement(index)
  }

  def mask(width: Int): BigInt = IntentionType.mask(width)
}

/** Serializable FIRRTL annotation matching CIRCT's overflow binding for Storage camRead. */
private[IntentionModel] final case class IntentionOverflowAnnotation(
  target: ReferenceTarget, storage: Long, op: Int
) extends SingleTargetAnnotation[ReferenceTarget] {
  def duplicate(target: ReferenceTarget): IntentionOverflowAnnotation = copy(target = target)
}

private[IntentionModel] final case class IntentionWritePort(
  guard: ValueId, index: ValueId, value: ValueId
)

private[IntentionModel] object IntentionIRBuilder {
  final case class Captured(id: ValueId, data: Data, tpe: IntentionType, read: Option[OpId])
}

/** Data identities live only here and are released after Stage sealing. */
final class IntentionIRBuilder(
  val id: IntentionId, val entries: Int, val layout: EntryLayout, val initial: InitialState
) {
  import IntentionIRBuilder.Captured
  private val captured = ArrayBuffer.empty[Captured]
  private val ops = ArrayBuffer.empty[IntentionOperation]
  private val functionIds = ArrayBuffer.empty[FunctionId]

  private[IntentionModel] def function[T <: Data, R <: Data](
    makeInput: () => T, makeParams: Vector[() => Data],
    callback: (T, Vector[Data]) => R, normalize: Option[() => R], source: SourceLoc
  )(implicit session: IntentionSession): (FunctionId, R) = {
    open()
    val (fid, resultType) = IntentionFunction.capture(
      makeInput, makeParams, callback, normalize, source, namePrefix = "StorageFunction"
    )
    functionIds += fid
    (fid, resultType)
  }
  private var closed = false
  private var sealedIR: Option[IntentionIR] = None
  private def open(): Unit = require(!closed && sealedIR.isEmpty, "storage capture is closed")
  private[IntentionModel] def nextOp: OpId = { open(); OpId(ops.size) }
  private[IntentionModel] def capture(data: Data, tpe: IntentionType, read: Option[OpId] = None): ValueId = {
    open()
    require(data.getWidth == EntryLayout.width(tpe), "captured value width mismatch")
    val value = ValueId(captured.size)
    captured += Captured(value, data, tpe, read)
    value
  }
  private[IntentionModel] def read(
    index: ValueId, data: Data, path: Option[Vector[FieldStep]], source: SourceLoc
  ): Unit = {
    val op = nextOp
    val tpe = path.map(EntryLayout.field(layout, _)._1).getOrElse(layout.`type`)
    val result = capture(data, tpe, Some(op))
    ops += (path match {
      case Some(p) => ReadFieldOp(op, ops.size, Operand(index), p, result, source)
      case None => ReadOp(op, ops.size, Operand(index), result, source)
    })
  }
  private[IntentionModel] def write(
    guard: ValueId, index: ValueId, value: ValueId, path: Option[Vector[FieldStep]], source: SourceLoc
  ): Unit = {
    val op = nextOp
    ops += (path match {
      case Some(p) => WriteFieldOp(op, ops.size, Operand(guard), Operand(index), p, Operand(value), source)
      case None => WriteOp(op, ops.size, Operand(guard), Operand(index), Operand(value), source)
    })
  }
  private[IntentionModel] def operations: Vector[IntentionOperation] = ops.toVector
  private[IntentionModel] def update(
    guard: ValueId, function: FunctionId, params: Vector[ValueId], source: SourceLoc,
    path: Option[Vector[FieldStep]] = None
  ): Unit = {
    val op = nextOp
    ops += (path match {
      case Some(p) => UpdateFieldOp(op, ops.size, Operand(guard), p, function, params.map(Operand), source)
      case None => UpdateOp(op, ops.size, Operand(guard), function, params.map(Operand), source)
    })
  }
  private[IntentionModel] def foreach(
    function: FunctionId, params: Vector[ValueId], results: Vector[Data], tpe: IntentionType, source: SourceLoc,
    path: Option[Vector[FieldStep]] = None
  ): Unit = {
    val op = nextOp
    val ids = results.map(capture(_, tpe, Some(op)))
    ops += (path match {
      case Some(p) => ForeachFieldOp(op, ops.size, p, function, params.map(Operand), ids, source)
      case None => ForeachOp(op, ops.size, function, params.map(Operand), ids, source)
    })
  }
  private[IntentionModel] def camQuery(
    query: CamQuery, function: FunctionId, params: Vector[ValueId],
    results: Vector[(Data, IntentionType)], source: SourceLoc, enabled: Option[ValueId] = None
  ): Unit = {
    val op = nextOp
    val ids = results.map { case (data, tpe) => capture(data, tpe, Some(op)) }
    ops += CamQueryOp(op, ops.size, query, function, params.map(Operand), ids, source, enabled.map(Operand))
  }
  private[IntentionModel] def camWrite(
    function: FunctionId, guard: ValueId, params: Vector[ValueId], path: Option[Vector[FieldStep]],
    value: ValueId, source: SourceLoc
  ): Unit = {
    val op = nextOp
    ops += CamWriteOp(op, ops.size, Operand(guard), function, params.map(Operand), path, Operand(value), source)
  }
  private[IntentionModel] def writes: Vector[IntentionWritePort] = ops.collect {
    case WriteOp(_, _, guard, index, value, _) => IntentionWritePort(guard.value, index.value, value.value)
    case WriteFieldOp(_, _, guard, index, _, value, _) => IntentionWritePort(guard.value, index.value, value.value)
  }.toVector
  private[IntentionModel] def data(id: ValueId): Data = captured(id.value).data
  private[IntentionModel] def closeCapture(): Unit = { open(); closed = true }

  /** Called explicitly by the Stage annotation conversion after elaboration. */
  def seal(
    instancePath: String, clock: SignalRef, reset: ResetSpec, resolve: Data => SignalRef,
    definitions: Vector[IntentionFunction] = Vector.empty
  ): IntentionIR = sealedIR.getOrElse {
    require(closed, "close capture before sealing")
    val values = captured.map { c =>
      val binding = c.read match {
        case Some(op) => ReadResultValue(op, resolve(c.data))
        case None => c.data.litOption match {
          case Some(bits) => ConstantValue(bits & EntryLayout.mask(EntryLayout.width(c.tpe)))
          case None => SignalValue(resolve(c.data))
        }
      }
      IntentionValue(c.id, c.tpe, binding)
    }.toVector
    val byId = definitions.map(f => f.id -> f).toMap
    val functions = functionIds.map(fid => byId.getOrElse(fid,
      throw new IllegalArgumentException(s"function $fid has not been lowered"))).toVector
    val ir = IntentionIR(id, Some(instancePath), entries, layout, clock, reset, initial,
      values, ops.toVector, functions)
    sealedIR = Some(ir)
    captured.clear()
    ops.clear()
    functionIds.clear()
    ir
  }
}
