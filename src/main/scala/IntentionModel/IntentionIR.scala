// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3._
import firrtl.AnnotationSeq
import firrtl.annotations.TargetToken
import firrtl.annotations.{NoTargetAnnotation, ReferenceTarget}
import firrtl.options.Unserializable
import firrtl.options.{Dependency, Phase}
import firrtl.stage.FirrtlCircuitAnnotation
import scala.collection.mutable.ArrayBuffer
import utils.QueueModel.FieldOf

final case class IntentionId(value: Long)
final case class OpId(value: Int)
final case class ValueId(value: Int)
final case class SourceLoc(file: String, line: Int, column: Option[Int] = None)

sealed trait IntentionType
final case class UIntType(width: Int) extends IntentionType
final case class SIntType(width: Int) extends IntentionType
/** Fields follow Chisel getElements order, from least to most significant. */
final case class BundleType(fields: Vector[(String, IntentionType)]) extends IntentionType
final case class VecType(size: Int, element: IntentionType) extends IntentionType

sealed trait FieldStep
final case class BundleField(name: String) extends FieldStep
final case class VecElement(index: Int) extends FieldStep
final case class EntryField(path: Vector[FieldStep], `type`: IntentionType, offset: Int, width: Int) {
  def signed: Boolean = `type`.isInstanceOf[SIntType]
}
final case class EntryLayout(
  @upickle.implicits.key("shape") `type`: IntentionType,
  @upickle.implicits.key("totalWidth") width: Int,
  @upickle.implicits.key("leaves") fields: Vector[EntryField],
  packing: String
)

/** A source-level, elaborated FIRRTL target, before lowering or renaming. */
final case class SignalRef(target: String, tpe: IntentionType)
sealed trait ValueBinding
final case class SignalValue(signal: SignalRef) extends ValueBinding
final case class ConstantValue(bits: BigInt) extends ValueBinding
final case class ReadResultValue(op: OpId, signal: SignalRef) extends ValueBinding
final case class IntentionValue(id: ValueId, tpe: IntentionType, binding: ValueBinding)
final case class Operand(value: ValueId)
/** Reset semantics of the executable model, with the source signal's identity.
  * A clock-sampled model uses synchronous=true even for an AsyncReset source;
  * this flag describes model timing rather than the source signal's reset type.
  */
final case class ResetSpec(signal: SignalRef, synchronous: Boolean, activeHigh: Boolean)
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
  schemaVersion: Int,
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
)

object IntentionIR {
  val CurrentVersion = 8
}

object EntryLayout {
  val Packing = "chisel-asUInt-lsb-first-v1"

  def width(tpe: IntentionType): Int = tpe match {
    case UIntType(w) => require(w > 0, "UInt width must be positive"); w
    case SIntType(w) => require(w > 0, "SInt width must be positive"); w
    case BundleType(fields) =>
      require(fields.nonEmpty, "empty bundles are unsupported")
      require(fields.map(_._1).distinct.size == fields.size, "duplicate bundle fields")
      require(fields.forall(_._1.nonEmpty), "empty field name")
      fields.foldLeft(0)((n, f) => Math.addExact(n, width(f._2)))
    case VecType(size, element) =>
      require(size > 0, "empty vectors are unsupported")
      Math.multiplyExact(size, width(element))
  }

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

  def fromData(data: Data): EntryLayout = {
    def shape(d: Data): IntentionType = d match {
      case u: UInt => UIntType(u.getWidth)
      case s: SInt => SIntType(s.getWidth)
      case b: Bundle => BundleType(b.elements.toVector.map { case (name, child) => name -> shape(child) })
      case v: Vec[_] =>
        require(v.length > 0, "empty vectors are unsupported")
        val element = shape(v(0))
        require(v.getElements.forall(d => shape(d) == element), "heterogeneous vector")
        VecType(v.length, element)
      case _: Record => throw new IllegalArgumentException("custom/opaque Records are unsupported")
      case _ => throw new IllegalArgumentException(s"unsupported storage data type: ${d.getClass.getName}")
    }
    get(shape(data))
  }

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

  def mask(width: Int): BigInt = { require(width > 0); (BigInt(1) << width) - 1 }
}

/** Stage consumes these exact capture anchors before calling firtool. */
private[IntentionModel] final case class IntentionWiringAnnotation(
  module: String,
  wires: Vector[String],
  instances: Vector[String],
  defaults: Vector[ReferenceTarget],
  constants: Vector[(ReferenceTarget, BigInt)],
  connections: Vector[(ReferenceTarget, ReferenceTarget)]
) extends NoTargetAnnotation with Unserializable

private[IntentionModel] final case class IntentionPendingIRAnnotation(finish: () => Unit)
  extends NoTargetAnnotation with Unserializable

/** Explicit per-elaboration ownership: IDs restart in a new session. */
final class IntentionIRSession {
  private var nextId = 0L
  private val artifacts = ArrayBuffer.empty[IntentionIR]
  private var nextFunctionId = 0L
  private val functionArtifacts = ArrayBuffer.empty[IntentionFunction]
  private[IntentionModel] def allocateFunction(): FunctionId = {
    val id = FunctionId(nextFunctionId)
    nextFunctionId = Math.addExact(nextFunctionId, 1L)
    id
  }
  private[IntentionModel] def recordFunction(f: IntentionFunction): Unit = {
    require(!functionArtifacts.exists(_.id == f.id), "duplicate function ID")
    functionArtifacts += f
  }
  def functions: Vector[IntentionFunction] = functionArtifacts.toVector
  private[IntentionModel] def allocate(): IntentionId = {
    val id = IntentionId(nextId)
    nextId = Math.addExact(nextId, 1L)
    id
  }
  private[IntentionModel] def record(ir: IntentionIR): Unit = {
    require(!artifacts.exists(_.id == ir.id), "duplicate storage instance ID")
    artifacts += ir
  }
  def models: Vector[IntentionIR] = artifacts.toVector
}

private[IntentionModel] final case class IntentionWritePort(
  guard: ValueId, index: ValueId, value: ValueId
)

/** Data identities live only here and are released after Stage sealing. */
final class IntentionIRBuilder(
  val id: IntentionId, val entries: Int, val layout: EntryLayout, val initial: InitialState
) {
  private final case class Captured(id: ValueId, data: Data, tpe: IntentionType, read: Option[OpId])
  private val captured = ArrayBuffer.empty[Captured]
  private val ops = ArrayBuffer.empty[IntentionOperation]
  private val functionIds = ArrayBuffer.empty[FunctionId]

  private[IntentionModel] def function[T <: Data, R <: Data](
    makeInput: () => T, makeParams: Vector[() => Data],
    callback: (T, Vector[Data]) => R, normalize: Option[() => R], source: SourceLoc
  )(implicit session: IntentionIRSession): (FunctionId, R) = {
    open()
    val fid = session.allocateFunction()
    val module = chisel3.Module(new IntentionFunctionModule(fid, makeInput, makeParams,
      callback, normalize, source, session))
    module.arguments.foreach(argument => argument := 0.U.asTypeOf(argument))
    functionIds += fid
    (fid, module.resultType)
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
    val ir = IntentionIR(IntentionIR.CurrentVersion, id, Some(instancePath), entries, layout, clock, reset, initial,
      values, ops.toVector, functions)
    sealedIR = Some(ir)
    captured.clear()
    ops.clear()
    functionIds.clear()
    ir
  }
}

/** Lift captured declarations and their dependencies, preserving guarded connects.
  * This runs on elaborated FIRRTL, before CIRCT; it never recognizes storage patterns.
  */
class IntentionCapturePhase extends Phase {
  import firrtl.ir.{UIntType => FirrtlUIntType, _}
  import xiangshan.transforms.Helpers._

  override def prerequisites = Seq(Dependency[chisel3.stage.phases.Convert])
  override def optionalPrerequisiteOf = Seq(Dependency[circt.stage.phases.CIRCT])
  override def invalidates(a: Phase): Boolean = false

  override def transform(annotations: AnnotationSeq): AnnotationSeq = {
    val wiring = annotations.collect { case a: IntentionWiringAnnotation => a }
    if (wiring.isEmpty) return annotations
    val byModule = wiring.groupBy(_.module)
    def expression(target: ReferenceTarget, owner: String): Expression = {
      require(target.module == owner && target.path.size <= 1, "nonlocal storage capture target")
      val root: Expression = target.path.headOption match {
        case Some((instance, _)) => SubField(Reference(instance.value), target.ref)
        case None => Reference(target.ref)
      }
      target.component.foldLeft(root) {
        case (e, TargetToken.Field(name)) => SubField(e, name)
        case (e, TargetToken.Index(index)) => SubIndex(e, index, UnknownType)
        case _ => throw new IllegalArgumentException("unsupported storage target component")
      }
    }
    val circuits = annotations.collect { case c: FirrtlCircuitAnnotation => c }
    require(circuits.size == 1, "storage capture requires one elaborated circuit")
    val seen = scala.collection.mutable.Set.empty[String]
    def module(m: DefModule): DefModule = m match {
      case mod: Module if byModule.contains(mod.name) =>
        seen += mod.name
        val captures = byModule(mod.name)
        val wires = captures.flatMap(_.wires).toSet
        val instances = captures.flatMap(_.instances).toSet
        // Preserve shared expression nodes while exposing capture dependencies.
        // Register updates and wire assignments retain their original guards.
        val sources = scala.collection.mutable.Map.empty[String, Statement]
        val names = scala.collection.mutable.Set.empty[String] ++ mod.ports.map(_.name)
        val scopedNames = scala.collection.mutable.Set.empty[String]
        def collectNodes(statement: Statement, scoped: Boolean): Unit = {
          statement match {
            case declaration: IsDeclaration =>
              names += declaration.name
              if (scoped) scopedNames += declaration.name
            case _ => ()
          }
          statement match {
            case node: DefNode => sources(node.name) = node
            case register: DefRegister => sources(register.name) = register
            case register: DefRegisterWithReset => sources(register.name) = register
            case wire: DefWire => sources(wire.name) = wire
            case instance: DefInstance => sources(instance.name) = instance
            case condition: Conditionally =>
              collectNodes(condition.conseq, true)
              collectNodes(condition.alt, true)
            case block: Block => block.stmts.foreach(collectNodes(_, scoped))
            case _ => ()
          }
        }
        collectNodes(mod.body, false)
        val referencedDeclarations = scala.collection.mutable.ArrayBuffer.empty[String]
        val requested = scala.collection.mutable.Set.empty[String]
        def expose(expression: Expression): Expression = expression match {
          case reference: Reference =>
            if (sources.contains(reference.name) && requested.add(reference.name)) referencedDeclarations += reference.name
            reference
          case value: DoPrim => value.copy(args = value.args.map(expose))
          case value: Mux => value.copy(cond = expose(value.cond),
            tval = expose(value.tval), fval = expose(value.fval))
          case value: ValidIf => value.copy(cond = expose(value.cond), value = expose(value.value))
          case value: SubField => value.copy(expr = expose(value.expr))
          case value: SubIndex => value.copy(expr = expose(value.expr))
          case value: SubAccess => value.copy(expr = expose(value.expr), index = expose(value.index))
          case other => other
        }
        val connections = captures.flatMap(_.connections).map { case (sink, source) =>
          Connect(NoInfo, expression(sink, mod.name), expose(expression(source, mod.name)))
        }
        val liftedDeclarations = scala.collection.mutable.Map.empty[String, Statement]
        var nextDeclaration = 0
        while (nextDeclaration < referencedDeclarations.size) {
          val name = referencedDeclarations(nextDeclaration)
          nextDeclaration += 1
          // Mark before inspecting reset/clock expressions, which may reference it.
          liftedDeclarations(name) = sources(name)
          liftedDeclarations(name) = sources(name) match {
            case node: DefNode => node.copy(value = expose(node.value))
            case register: DefRegister => register.copy(clock = expose(register.clock))
            case register: DefRegisterWithReset => register.copy(clock = expose(register.clock),
              reset = expose(register.reset), init = expose(register.init))
            case wire: DefWire => wire
            case instance: DefInstance => instance
          }
        }
        def invalidateInputs(value: Expression, tpe: Type, input: Boolean): Vector[Statement] = tpe match {
          case firrtl.ir.BundleType(fields) => fields.toVector.flatMap(field =>
            invalidateInputs(SubField(value, field.name), field.tpe, input != (field.flip == Flip)))
          case firrtl.ir.VectorType(element, size) => (0 until size).toVector.flatMap(index =>
            invalidateInputs(SubIndex(value, index, element), element, input))
          case _ => if (input) Vector(IsInvalid(NoInfo, value)) else Vector.empty
        }
        def instanceInvalid(instance: DefInstance, name: String, inputs: Boolean): Vector[Statement] =
          circuits.head.circuit.modules.find(_.name == instance.module).get.ports.toVector.flatMap(port =>
            invalidateInputs(SubField(Reference(name), port.name), port.tpe,
              (port.direction == Input) == inputs))
        def passive(tpe: Type): Type = tpe match {
          case firrtl.ir.BundleType(fields) => firrtl.ir.BundleType(fields.map(field =>
            field.copy(flip = Default, tpe = passive(field.tpe))))
          case firrtl.ir.VectorType(element, size) => firrtl.ir.VectorType(passive(element), size)
          case other => other
        }
        // Retain scoped initialization checks while exposing a declaration to the
        // bridge. These unused wires are removed only after FIRRTL checks them.
        val checks = liftedDeclarations.toVector.sortBy(_._1).collect {
          case (name, _: DefWire) if scopedNames(name) && !wires(name) => name
          case (name, _: DefInstance) if scopedNames(name) && !instances(name) => name
        }.map { name =>
          var check = s"_storage_scope_$name"
          while (names(check)) check += "_"
          names += check
          name -> check
        }.toMap
        def checkedSink(value: Expression): Option[Expression] = value match {
          case Reference(name, tpe) => checks.get(name).map(Reference(_, tpe))
          case field: SubField => checkedSink(field.expr).map(value => field.copy(expr = value))
          case index: SubIndex => checkedSink(index.expr).map(value => index.copy(expr = value))
          case access: SubAccess => checkedSink(access.expr).map(value => access.copy(expr = value))
          case _ => None
        }
        val declarations = scala.collection.mutable.ArrayBuffer.empty[Statement]
        val foundWires = scala.collection.mutable.Set.empty[String]
        val foundInstances = scala.collection.mutable.Set.empty[String]
        def lift(s: Statement): Statement = s match {
          case node: DefNode if liftedDeclarations.contains(node.name) =>
            declarations += liftedDeclarations(node.name); EmptyStmt
          case r: DefRegister if liftedDeclarations.contains(r.name) =>
            declarations += liftedDeclarations(r.name); EmptyStmt
          case r: DefRegisterWithReset if liftedDeclarations.contains(r.name) =>
            declarations += liftedDeclarations(r.name); EmptyStmt
          case w: DefWire if wires(w.name) =>
            require(w.tpe.isInstanceOf[FirrtlUIntType], "storage capture wires must be packed UInt")
            declarations += w; foundWires += w.name; EmptyStmt
          case w: DefWire if checks.contains(w.name) =>
            declarations += w; w.copy(name = checks(w.name))
          case w: DefWire if liftedDeclarations.contains(w.name) =>
            declarations += w; EmptyStmt
          case i: DefInstance if instances(i.name) =>
            declarations += i; foundInstances += i.name; EmptyStmt
          case i: DefInstance if checks.contains(i.name) =>
            declarations += i
            val ports = circuits.head.circuit.modules.find(_.name == i.module).get.ports
            val tpe = firrtl.ir.BundleType(ports.map(port => Field(port.name, Default, passive(port.tpe))))
            Block(Vector(DefWire(i.info, checks(i.name), tpe)) ++ instanceInvalid(i, checks(i.name), false))
          case i: DefInstance if liftedDeclarations.contains(i.name) =>
            declarations += i; EmptyStmt
          case c: Connect => checkedSink(c.loc).fold[Statement](c)(sink => Block(Seq(c, c.copy(loc = sink))))
          case i: IsInvalid => checkedSink(i.expr).fold[Statement](i)(sink => Block(Seq(i, i.copy(expr = sink))))
          case other => other.mapStmt(lift)
        }
        val body = lift(mod.body)
        require(foundWires.toSet == wires && foundInstances.toSet == instances, "missing storage capture anchors")
        val defaults = foundWires.toVector.sorted.map(name => ReferenceTarget(
          circuits.head.circuit.main, mod.name, Seq.empty, name, Seq.empty)) ++ captures.flatMap(_.defaults)
        val zero = defaults.map(t => Connect(NoInfo, expression(t, mod.name), UIntLiteral(0, IntWidth(1))))
        val invalid = liftedDeclarations.toVector.sortBy(_._1).flatMap {
          case (_, wire: DefWire) if checks.contains(wire.name) => Vector(IsInvalid(NoInfo, Reference(wire.name)))
          case (_, instance: DefInstance) if checks.contains(instance.name) => instanceInvalid(instance, instance.name, true)
          case _ => Vector.empty
        }
        val constants = captures.flatMap(_.constants).map { case (sink, value) =>
          Connect(NoInfo, expression(sink, mod.name), UIntLiteral(value, IntWidth(math.max(1, value.bitLength))))
        }
        mod.copy(body = Block(declarations.toVector ++ zero ++ invalid ++ Vector(body) ++ constants ++ connections))
      case other => other
    }
    val updated = circuits.head.copy(circuit = circuits.head.circuit.mapModule(module))
    require(seen.toSet == byModule.keySet, "unresolved storage module anchor")
    annotations.flatMap {
      case _: FirrtlCircuitAnnotation => Seq(updated)
      case _: IntentionWiringAnnotation => Seq.empty
      case other => Seq(other)
    }
  }
}
