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
final case class StorageValue(id: ValueId, tpe: IntentionType, binding: ValueBinding)
final case class Operand(value: ValueId)
sealed trait InitialState
case object UnspecifiedInitialState extends InitialState
/** Reset values are unsigned bit patterns at the selected scalar field's width. */
final case class FieldInitialValue(path: Vector[FieldStep], value: BigInt)
/** Omitted fields receive no reset assignment and retain their normal write behavior. */
final case class FieldInitialState(fields: Vector[Vector[FieldInitialValue]]) extends InitialState

sealed trait StorageOperation { def id: OpId; def ordinal: Int; def source: SourceLoc }
final case class ReadOp(
  id: OpId, ordinal: Int, index: Operand, result: ValueId, source: SourceLoc
) extends StorageOperation
final case class ReadFieldOp(
  id: OpId, ordinal: Int, index: Operand, fieldPath: Vector[FieldStep],
  result: ValueId, source: SourceLoc
) extends StorageOperation
final case class WriteOp(
  id: OpId, ordinal: Int, guard: Operand, index: Operand, value: Operand, source: SourceLoc
) extends StorageOperation
final case class WriteFieldOp(
  id: OpId, ordinal: Int, guard: Operand, index: Operand,
  fieldPath: Vector[FieldStep], value: Operand, source: SourceLoc
) extends StorageOperation

sealed trait CamQuery
case object AnyMatch extends CamQuery
case object HitVector extends CamQuery
case object HitIndices extends CamQuery
final case class ReadMatches(maxHits: Int) extends CamQuery
final case class CamQueryOp(
  id: OpId, ordinal: Int, query: CamQuery, predicate: FunctionId,
  params: Vector[Operand], results: Vector[ValueId], source: SourceLoc,
  enabled: Option[Operand] = None
) extends StorageOperation
final case class CamWriteOp(
  id: OpId, ordinal: Int, guard: Operand, predicate: FunctionId,
  params: Vector[Operand], fieldPath: Option[Vector[FieldStep]], value: Operand, source: SourceLoc
) extends StorageOperation
final case class UpdateOp(
  id: OpId, ordinal: Int, guard: Operand, transform: FunctionId, params: Vector[Operand], source: SourceLoc
) extends StorageOperation
final case class ForeachOp(
  id: OpId, ordinal: Int, transform: FunctionId, params: Vector[Operand], results: Vector[ValueId], source: SourceLoc
) extends StorageOperation
final case class UpdateFieldOp(
  id: OpId, ordinal: Int, guard: Operand, fieldPath: Vector[FieldStep],
  transform: FunctionId, params: Vector[Operand], source: SourceLoc
) extends StorageOperation
final case class ForeachFieldOp(
  id: OpId, ordinal: Int, fieldPath: Vector[FieldStep], transform: FunctionId,
  params: Vector[Operand], results: Vector[ValueId], source: SourceLoc
) extends StorageOperation

/** Immutable Storage boundary IR: no Chisel objects, callbacks, or runtime state. */
final case class StorageIR(
  id: IntentionId,
  instancePath: Option[String],
  entries: Int,
  entry: EntryLayout,
  clock: SignalRef,
  reset: ResetSpec,
  initial: InitialState,
  values: Vector[StorageValue],
  operations: Vector[StorageOperation],
  functions: Vector[IntentionFunction] = Vector.empty
) extends CapturedIntention {
  override def validateForExport(): Unit = StorageIR.validateForExport(this)
  override def encodeMLIR(sourceDirectory: Path): String = StorageMLIR.encode(this, sourceDirectory)
}

object StorageIR {
  /** Check the serializer invariants that the emitted MLIR cannot carry. */
  def validateForExport(ir: StorageIR): Unit = {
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
      case StorageValue(id, _, ReadResultValue(op, _)) =>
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

private[IntentionModel] final case class StorageWritePort(
  guard: ValueId, index: ValueId, value: ValueId
)

private[IntentionModel] object StorageIRBuilder {
  final case class Captured(id: ValueId, data: Data, tpe: IntentionType, read: Option[OpId])
}

/** Nested Storage builder: Data identities live only here and are released after Stage sealing. */
final class StorageIRBuilder(
  val id: IntentionId, val entries: Int, val layout: EntryLayout, val initial: InitialState
) {
  import StorageIRBuilder.Captured
  private val captured = ArrayBuffer.empty[Captured]
  private val ops = ArrayBuffer.empty[StorageOperation]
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
  private var sealedIR: Option[StorageIR] = None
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
  private[IntentionModel] def operations: Vector[StorageOperation] = ops.toVector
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
  private[IntentionModel] def writes: Vector[StorageWritePort] = ops.collect {
    case WriteOp(_, _, guard, index, value, _) => StorageWritePort(guard.value, index.value, value.value)
    case WriteFieldOp(_, _, guard, index, _, value, _) => StorageWritePort(guard.value, index.value, value.value)
  }.toVector
  private[IntentionModel] def data(id: ValueId): Data = captured(id.value).data
  private[IntentionModel] def closeCapture(): Unit = { open(); closed = true }

  /** Called explicitly by the Stage annotation conversion after elaboration. */
  def seal(
    instancePath: String, clock: SignalRef, reset: ResetSpec, resolve: Data => SignalRef,
    definitions: Vector[IntentionFunction] = Vector.empty
  ): StorageIR = sealedIR.getOrElse {
    require(closed, "close capture before sealing")
    val values = captured.map { c =>
      val binding = c.read match {
        case Some(op) => ReadResultValue(op, resolve(c.data))
        case None => c.data.litOption match {
          case Some(bits) => ConstantValue(bits & EntryLayout.mask(EntryLayout.width(c.tpe)))
          case None => SignalValue(resolve(c.data))
        }
      }
      StorageValue(c.id, c.tpe, binding)
    }.toVector
    val byId = definitions.map(f => f.id -> f).toMap
    val functions = functionIds.map(fid => byId.getOrElse(fid,
      throw new IllegalArgumentException(s"function $fid has not been lowered"))).toVector
    val ir = StorageIR(id, Some(instancePath), entries, layout, clock, reset, initial,
      values, ops.toVector, functions)
    sealedIR = Some(ir)
    captured.clear()
    ops.clear()
    functionIds.clear()
    ir
  }
}

/** Storage-specific MLIR serializer built on the generic IntentionMLIR writer. */
object StorageMLIR {
  import IntentionMLIR._

  private def path(steps: Vector[FieldStep]): String = array(steps.map {
    case BundleField(name) => quote(name)
    case VecElement(index) => integer(index)
  })

  def encode(ir: StorageIR, sourceDirectory: Path): String = {
    val values = ir.values.map(v => v.id -> v).toMap
    val lines = scala.collection.mutable.ArrayBuffer.empty[String]
    ir.functions.foreach { function =>
      lines += writeFunction(function, sourceDirectory)
    }

    def emit(
      name: String,
      inputs: Vector[ValueId],
      outputs: Vector[ValueId],
      attrs: Vector[String],
      source: Option[SourceLoc] = None
    ): Unit = {
      lines += operation(
        name = s"intention.$name",
        inputs = inputs.map(v => s"%v${v.value}" -> values(v).tpe),
        outputs = outputs.map(v => s"%v${v.value}" -> values(v).tpe),
        attrs = attrs,
        source = source,
        indent = "    "
      )
    }

    ir.values.foreach { value =>
      val id = Vector(attribute("id", integer(value.id.value)))
      value.binding match {
        case SignalValue(ref) =>
          emit("signal", Vector.empty, Vector(value.id), id :+ attribute("signal", signal(ref)))
        case ConstantValue(bits) =>
          emit("constant", Vector.empty, Vector(value.id),
            id :+ attribute("bits", s"$bits : i${IntentionType.width(value.tpe)}"))
        case _: ReadResultValue => ()
      }
    }

    ir.operations.foreach { op =>
      def callback(id: FunctionId): String = attribute("callee", s"@function_${id.value}")
      def params(ps: Vector[Operand]): Vector[ValueId] = ps.map(_.value)
      def field(p: Vector[FieldStep]): String = attribute("field_path", path(p))
      val (name, inputs, outputs, extra) = op match {
        case ReadOp(_, _, index, result, _) =>
          ("read", Vector(index.value), Vector(result), Vector.empty[String])
        case ReadFieldOp(_, _, index, p, result, _) =>
          ("read_field", Vector(index.value), Vector(result), Vector(field(p)))
        case WriteOp(_, _, guard, index, value, _) =>
          ("write", Vector(guard.value, index.value, value.value), Vector.empty[ValueId], Vector.empty[String])
        case WriteFieldOp(_, _, guard, index, p, value, _) =>
          ("write_field", Vector(guard.value, index.value, value.value), Vector.empty[ValueId], Vector(field(p)))
        case UpdateOp(_, _, guard, f, ps, _) =>
          ("update", guard.value +: params(ps), Vector.empty[ValueId], Vector(callback(f)))
        case UpdateFieldOp(_, _, guard, p, f, ps, _) =>
          ("update_field", guard.value +: params(ps), Vector.empty[ValueId], Vector(callback(f), field(p)))
        case ForeachOp(_, _, f, ps, results, _) =>
          ("foreach", params(ps), results, Vector(callback(f)))
        case ForeachFieldOp(_, _, p, f, ps, results, _) =>
          ("foreach_field", params(ps), results, Vector(callback(f), field(p)))
        case CamWriteOp(_, _, guard, f, ps, p, value, _) =>
          ("cam_write", Vector(guard.value, value.value) ++ params(ps), Vector.empty[ValueId],
            Vector(callback(f), field(p.getOrElse(Vector.empty))))
        case CamQueryOp(_, _, query, f, ps, results, _, enabled) =>
          val (kind, hits) = query match {
            case AnyMatch => "AnyMatch" -> 0
            case HitVector => "HitVector" -> 0
            case HitIndices => "HitIndices" -> 0
            case ReadMatches(n) => "ReadMatches" -> n
          }
          ("cam_query", enabled.toVector.map(_.value) ++ params(ps), results,
            Vector(callback(f), attribute("query", quote(kind)), attribute("max_hits", integer(hits)),
              attribute("has_enable", enabled.nonEmpty.toString)))
      }
      val attrs = Vector(attribute("id", integer(op.id.value)), attribute("ordinal", integer(op.ordinal))) ++ extra
      val bindings = if (outputs.isEmpty) Vector.empty else Vector(
        attribute("result_ids", integers(outputs.map(_.value.toLong))),
        attribute("result_signals", array(outputs.map { id =>
          values(id).binding match {
            case ReadResultValue(_, ref) => signal(ref)
            case _ => throw new IllegalArgumentException("result must have a hardware binding")
          }
        }))
      )
      emit(name, inputs, outputs, attrs ++ bindings, Some(op.source))
    }

    val initial = ir.initial match {
      case UnspecifiedInitialState => Vector.empty[String]
      case FieldInitialState(entries) => entries.map { fields =>
        array(fields.map { field =>
          val width = EntryLayout.field(ir.entry, field.path)._3
          s"{path = ${path(field.path)}, value = ${field.value} : i$width}"
        })
      }
    }

    val attrs = Vector(
      attribute("sym_name", quote(s"storage_${ir.id.value}")),
      attribute("id", integer(ir.id.value)),
      attribute("entries", integer(ir.entries)),
      attribute("entry", dataType(ir.entry.`type`)),
      attribute("packing", quote(ir.entry.packing)),
      attribute("clock", signal(ir.clock)),
      attribute("reset", signal(ir.reset.signal)),
      attribute("synchronous", ir.reset.synchronous.toString),
      attribute("active_high", ir.reset.activeHigh.toString),
      attribute("initialized", (ir.initial != UnspecifiedInitialState).toString),
      attribute("initial", array(initial))
    ) ++ ir.instancePath.map(p => attribute("instance_path", quote(p)))

    "  \"intention.storage\"() ({\n" + lines.mkString("\n") +
      s"\n  }) {${attrs.mkString(", ")}} : () -> ()\n"
  }

  def encodeModule(models: Vector[StorageIR], sourceDirectory: Path): String =
    IntentionMLIR.encode(models, sourceDirectory)
}
