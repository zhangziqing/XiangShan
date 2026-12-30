// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3._
import circt.stage.FirtoolOption
import firrtl.AnnotationSeq
import firrtl.annotations.NoTargetAnnotation
import firrtl.options.{Dependency, Phase, Unserializable}
import firrtl.stage.FirrtlCircuitAnnotation
import java.nio.file.Path
import scala.collection.mutable.ArrayBuffer
import scala.reflect.ClassTag
import scala.util.DynamicVariable

final case class IntentionId(value: Long)
final case class SourceLoc(file: String, line: Int, column: Option[Int] = None)

object SourceLoc {
  def capture(excludeFiles: Set[String] = Set.empty): SourceLoc = {
    val ignored = excludeFiles + "IntentionCapture.scala"
    val frame = Thread.currentThread().getStackTrace.find { f =>
      val name = f.getClassName
      f.getLineNumber > 0 && f.getFileName != null && !ignored.contains(f.getFileName) &&
        !Seq("java.", "scala.", "chisel3.").exists(name.startsWith)
    }.getOrElse(throw new IllegalArgumentException("Intention operation has no source location"))
    SourceLoc(frame.getFileName, frame.getLineNumber)
  }
}

sealed trait IntentionType
final case class UIntType(width: Int) extends IntentionType
final case class SIntType(width: Int) extends IntentionType
/** Fields follow Chisel getElements order, from least to most significant. */
final case class BundleType(fields: Vector[(String, IntentionType)]) extends IntentionType
final case class VecType(size: Int, element: IntentionType) extends IntentionType

object IntentionType {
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

  def fromData(data: Data): IntentionType = data match {
    case u: UInt => UIntType(u.getWidth)
    case s: SInt => SIntType(s.getWidth)
    case b: Bundle => BundleType(b.elements.toVector.map { case (name, child) => name -> fromData(child) })
    case v: Vec[_] =>
      require(v.length > 0, "empty vectors are unsupported")
      val element = fromData(v(0))
      require(v.getElements.forall(d => fromData(d) == element), "heterogeneous vector")
      VecType(v.length, element)
    case _: Record => throw new IllegalArgumentException("custom/opaque Records are unsupported")
    case _ => throw new IllegalArgumentException(s"unsupported Intention data type: ${data.getClass.getName}")
  }

  def mask(width: Int): BigInt = { require(width > 0); (BigInt(1) << width) - 1 }
}

/** A source-level, elaborated FIRRTL target, before lowering or renaming. */
final case class SignalRef(target: String, tpe: IntentionType)

/** Reset semantics of the executable model, with the source signal's identity.
  * A clock-sampled model uses synchronous=true even for an AsyncReset source;
  * this flag describes model timing rather than the source signal's reset type.
  */
final case class ResetSpec(signal: SignalRef, synchronous: Boolean, activeHigh: Boolean)

/** Common boundary contract for any sealed domain Intention recorded in a session. */
trait CapturedIntention {
  def id: IntentionId
  def instancePath: Option[String]
  def validateForExport(): Unit = ()
  def encodeMLIR(sourceDirectory: Path): String
  def firtoolOptions: Seq[FirtoolOption] = Seq.empty
}

/** Explicit per-elaboration ownership shared across all Intention domains.
  * IDs and recorded artifacts restart in each new session.
  */
final class IntentionSession {
  private var nextId = 0L
  private val artifacts = ArrayBuffer.empty[CapturedIntention]
  private var nextFunctionId = 0L
  private val functionArtifacts = ArrayBuffer.empty[IntentionFunction]
  private val extraFirtoolOptions = ArrayBuffer.empty[FirtoolOption]
  private val domainStates = scala.collection.mutable.Map.empty[AnyRef, Any]

  def allocate(): IntentionId = {
    val id = IntentionId(nextId)
    nextId = Math.addExact(nextId, 1L)
    id
  }

  def record(artifact: CapturedIntention): Unit = {
    require(!artifacts.exists(_.id == artifact.id), s"duplicate Intention ID: ${artifact.id.value}")
    artifacts += artifact
  }

  def entries: Vector[CapturedIntention] = artifacts.toVector
  def entriesOf[A <: CapturedIntention](implicit ct: ClassTag[A]): Vector[A] =
    artifacts.collect { case a: A => a }.toVector
  def isEmpty: Boolean = artifacts.isEmpty
  def nonEmpty: Boolean = artifacts.nonEmpty

  def allocateFunction(): FunctionId = {
    val id = FunctionId(nextFunctionId)
    nextFunctionId = Math.addExact(nextFunctionId, 1L)
    id
  }

  private[IntentionModel] def recordFunction(function: IntentionFunction): Unit = {
    require(!functionArtifacts.exists(_.id == function.id), "duplicate function ID")
    functionArtifacts += function
  }

  def functions: Vector[IntentionFunction] = functionArtifacts.toVector
  def functionById(id: FunctionId): Option[IntentionFunction] = functionArtifacts.find(_.id == id)

  def addFirtoolOption(option: FirtoolOption): Unit = {
    if (!extraFirtoolOptions.contains(option)) extraFirtoolOptions += option
  }

  def firtoolOptions: Vector[FirtoolOption] = {
    val combined = ArrayBuffer.empty[FirtoolOption]
    def append(option: FirtoolOption): Unit = if (!combined.contains(option)) combined += option
    extraFirtoolOptions.foreach(append)
    artifacts.foreach(_.firtoolOptions.foreach(append))
    combined.toVector
  }

  /** Per-session extension slot for domain-local registries or deduplication state. */
  def domainState[A](key: AnyRef)(init: => A): A =
    domainStates.getOrElseUpdate(key, init).asInstanceOf[A]
}

object IntentionSession {
  private val currentSession = new DynamicVariable[Option[IntentionSession]](None)

  def current: Option[IntentionSession] = currentSession.value
  def requireCurrent: IntentionSession =
    currentSession.value.getOrElse(
      throw new IllegalStateException("No active IntentionSession in this elaboration scope")
    )

  private[IntentionModel] def withSession[A](session: IntentionSession = new IntentionSession)(
    body: IntentionSession => A
  ): A = {
    require(
      currentSession.value.isEmpty,
      "Nested IntentionSession scopes are not allowed; an IntentionSession is already active"
    )
    currentSession.withValue(Some(session))(body(session))
  }
}

/** Domain-specific stage annotation that binds a Chisel elaboration backend
  * into the shared IntentionSession.
  */
trait IntentionSessionScopeAnnotation extends NoTargetAnnotation with Unserializable {
  /** Unique domain key so conflicting duplicate backend annotations can be rejected. */
  def domainKey: String
  /** Wrap elaboration inside this domain's dynamic Chisel scope. */
  def withScope[A](session: IntentionSession)(body: => A): A
  /** Whether this scope requests MLIR export even when zero models are captured. */
  def enablesCompilation: Boolean = true
  /** Optional domain-specific firtool flags contributed to the session. */
  def firtoolOptions: Seq[FirtoolOption] = Seq.empty
}

/** Stage output carrying all Intention entries sealed and exported during elaboration. */
final case class IntentionResultAnnotation(
  entries: Vector[CapturedIntention]
) extends NoTargetAnnotation with Unserializable

/** Stage consumes these exact capture anchors before calling firtool. */
private[IntentionModel] final case class IntentionWiringAnnotation(
  module: String,
  wires: Vector[String],
  session: Option[IntentionSession] = None
) extends NoTargetAnnotation with Unserializable

/** Marker emitted by IntentionCapturePhase so IntentionExportPhase can verify
  * that lifted anchor wires are backed by an exporting IntentionSession.
  */
private[IntentionModel] final case class IntentionLiftedAnchorsAnnotation(
  sessions: Vector[Option[IntentionSession]]
) extends NoTargetAnnotation with Unserializable

private[IntentionModel] final case class IntentionCompilationAnnotation(
  session: IntentionSession,
  build: Path,
  emitWhenEmpty: Boolean = true
) extends NoTargetAnnotation with Unserializable

private[IntentionModel] final case class IntentionPendingCaptureAnnotation(
  session: IntentionSession,
  finish: () => Unit
) extends NoTargetAnnotation with Unserializable

/** Lift only explicitly annotated capture declarations, preserving guarded connects.
  * This runs on elaborated FIRRTL, before CIRCT; it never recognizes domain patterns.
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
    val circuits = annotations.collect { case c: FirrtlCircuitAnnotation => c }
    require(circuits.size == 1, "Intention capture requires one elaborated circuit")
    val seen = scala.collection.mutable.Set.empty[String]
    def module(m: DefModule): DefModule = m match {
      case mod: Module if byModule.contains(mod.name) =>
        seen += mod.name
        val captures = byModule(mod.name)
        val wires = captures.flatMap(_.wires).toSet
        val declarations = scala.collection.mutable.ArrayBuffer.empty[Statement]
        val foundWires = scala.collection.mutable.Set.empty[String]
        def lift(s: Statement): Statement = s match {
          case w: DefWire if wires(w.name) =>
            require(w.tpe.isInstanceOf[FirrtlUIntType], "Intention capture wires must be packed UInt")
            declarations += w; foundWires += w.name; EmptyStmt
          case other => other.mapStmt(lift)
        }
        val body = lift(mod.body)
        require(foundWires.toSet == wires, "missing Intention capture anchors")
        val defaults = foundWires.toVector.sorted.map(name =>
          Connect(NoInfo, Reference(name), UIntLiteral(0, IntWidth(1))))
        mod.copy(body = Block(declarations.toVector ++ defaults ++ Vector(body)))
      case other => other
    }
    val updated = circuits.head.copy(circuit = circuits.head.circuit.mapModule(module))
    require(seen.toSet == byModule.keySet, "unresolved Intention module anchor")
    annotations.flatMap {
      case _: FirrtlCircuitAnnotation => Seq(updated)
      case _: IntentionWiringAnnotation => Seq.empty
      case other => Seq(other)
    } :+ IntentionLiftedAnchorsAnnotation(wiring.map(_.session).toVector)
  }
}
