// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3._
import chisel3.Data._
import chisel3.experimental.{annotate, ChiselAnnotation}
import firrtl.annotations.NoTargetAnnotation
import firrtl.options.{Dependency, Phase, Unserializable}
import firrtl.stage.FirrtlCircuitAnnotation
import circt.stage.{FirtoolBinaryPath, FirtoolOption}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

final case class FunctionId(value: Long)

/** Function bodies are compiler IR, not a second expression language. */
final case class IntentionFunction(
  id: FunctionId,
  module: String,
  source: SourceLoc,
  inputs: Vector[IntentionType],
  output: IntentionType,
  body: String
)

object IntentionFunction {
  /** Instantiate a clockless callback capture module and record its FunctionId in `session`. */
  def capture[T <: Data, R <: Data](
    makeInput: () => T,
    makeParams: Vector[() => Data],
    callback: (T, Vector[Data]) => R,
    normalize: Option[() => R],
    source: SourceLoc,
    namePrefix: String = "IntentionFunction"
  )(implicit session: IntentionSession): (FunctionId, R) = {
    val fid = session.allocateFunction()
    val module = chisel3.Module(new IntentionFunctionModule(
      fid, makeInput, makeParams, callback, normalize, source, session, namePrefix
    ))
    module.arguments.foreach(argument => argument := 0.U.asTypeOf(argument))
    (fid, module.resultType)
  }
}

private[IntentionModel] final case class IntentionFunctionCaptureAnnotation(
  id: FunctionId, module: String, source: SourceLoc,
  inputs: Vector[IntentionType], output: IntentionType,
  session: IntentionSession
) extends NoTargetAnnotation with Unserializable

/** Instantiated synchronously at the domain API call. The callback executes once,
  * with its concrete Scala type, inside a clockless child module. No callback or
  * Data object survives in the sealed function definition.
  */
private[IntentionModel] class IntentionFunctionModule[T <: Data, R <: Data](
  id: FunctionId, makeInput: () => T, makeParams: Vector[() => Data],
  callback: (T, Vector[Data]) => R, normalize: Option[() => R],
  source: SourceLoc, session: IntentionSession, namePrefix: String = "IntentionFunction"
) extends RawModule {
  override def desiredName: String = s"${namePrefix}_${id.value}"
  private val prototype = makeInput()
  private val parameters = makeParams.map(_())
  private val prototypes = prototype +: parameters
  private val inputTypes = prototypes.map(IntentionType.fromData)
  private val inputWidths = inputTypes.map(IntentionType.width)
  require(inputWidths.forall(_ > 0), "function inputs must have positive known widths")
  private val input = IO(Input(prototype)).suggestName("argument_0")
  val arguments: Vector[Data] = Vector(input) ++ inputWidths.tail.zipWithIndex.map { case (width, i) =>
    IO(Input(UInt(width.W))).suggestName(s"argument_${i + 1}")
  }
  private val params = arguments.tail.zip(parameters).map { case (argument, p) => argument.asTypeOf(p).readOnly }
  private val raw = callback(input.readOnly, params)
  private val normalized = normalize.map { make =>
    val value = Wire(make())
    value := raw
    value
  }.getOrElse(raw)
  require(normalized.isWidthKnown, "function result must have explicit, known widths")
  val resultType: R = chiselTypeOf(normalized)
  private val outputType = IntentionType.fromData(resultType)
  private val outputWidth = IntentionType.width(outputType)
  require(outputWidth > 0, "function output must have a positive known width")
  val result = IO(Output(UInt(outputWidth.W)))
  result := normalized.asUInt
  annotate(new ChiselAnnotation {
    def toFirrtl = IntentionFunctionCaptureAnnotation(id, IntentionFunctionModule.this.name, source,
      inputTypes, outputType, session)
  })
}

/** Capture is complete before this phase; conversion and sealing happen here. */
class IntentionFunctionPhase extends Phase {
  override def prerequisites = Seq(Dependency[IntentionCapturePhase])
  override def optionalPrerequisiteOf = Seq(Dependency[circt.stage.phases.CIRCT])
  override def invalidates(a: Phase): Boolean = false
  override def transform(annotations: firrtl.AnnotationSeq): firrtl.AnnotationSeq = {
    val functions = annotations.collect { case a: IntentionFunctionCaptureAnnotation => a }
    val circuits = annotations.collect { case a: FirrtlCircuitAnnotation => a.circuit }
    require(circuits.size == 1, "function capture requires one circuit")
    val modules = circuits.head.modules.map(m => m.name -> m).toMap
    functions.foreach { a =>
      val module = modules(a.module).asInstanceOf[firrtl.ir.Module]
      val original = firrtl.ir.Circuit(firrtl.ir.NoInfo, Seq(module), module.name).serialize
      a.session.recordFunction(IntentionFunction(a.id, a.module, a.source,
        a.inputs, a.output, original))
    }
    val sealedAnnotations = annotations.flatMap {
      case _: IntentionFunctionCaptureAnnotation => Seq.empty
      case _: IntentionLiftedAnchorsAnnotation => Seq.empty
      case pending: IntentionPendingCaptureAnnotation => pending.finish(); Seq.empty
      case other => Seq(other)
    }
    sealedAnnotations.flatMap {
      case IntentionCompilationAnnotation(session, build, _) =>
        val source = build.toAbsolutePath.resolve("intention-input")
        val input = source.resolve("capture.mlir")
        Files.createDirectories(source)
        Files.write(input, IntentionIRMLIR.encode(session.entriesOf[IntentionIR], source).getBytes(UTF_8))
        val options = Seq(
          FirtoolOption(s"--intention-input=$input"),
          FirtoolOption(s"--intention-cpp-dir=${build.toAbsolutePath.resolve("generated-src/intention")}")) ++
          session.firtoolOptions ++
          (if (sys.env.get("INTENTION_STORAGE_BITMAPS").contains("0")) Seq(FirtoolOption("--cpp-disable-filter")) else Seq.empty)
        val binary = if (sealedAnnotations.exists(_.isInstanceOf[FirtoolBinaryPath])) Seq.empty
          else Seq(new FirtoolBinaryPath(IntentionFunctionCompiler.binary))
        options ++ binary
      case other => Seq(other)
    }
  }
}
