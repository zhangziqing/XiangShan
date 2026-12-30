// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3.RawModule
import chisel3.stage.ChiselGeneratorAnnotation
import circt.stage.{FirtoolBinaryPath, FirtoolOption}
import firrtl.AnnotationSeq
import firrtl.options.{Dependency, Phase, TargetDirAnnotation}
import firrtl.stage.FirrtlCircuitAnnotation
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

/** Domain-agnostic MLIR formatting primitives and top-level session serializer. */
object IntentionMLIR {
  def quote(value: String): String = {
    val bytes = value.getBytes(UTF_8).map(_ & 255)
    "\"" + bytes.map { b =>
      if (b >= 32 && b < 127 && b != 34 && b != 92) b.toChar.toString
      else "\\" + f"$b%02X"
    }.mkString + "\""
  }

  def array(values: Iterable[String]): String = values.mkString("[", ", ", "]")

  def integers(values: Iterable[Long]): String =
    if (values.isEmpty) "array<i64>" else values.mkString("array<i64: ", ", ", ">")

  def integer(value: Long): String = s"$value : i64"

  def attribute(key: String, value: String): String = s"$key = $value"

  def location(source: SourceLoc): String =
    s"loc(${quote(source.file)}:${source.line}:${source.column.getOrElse(0)})"

  def dataType(tpe: IntentionType, nested: Boolean = false): String = {
    val value = tpe match {
      case UIntType(width) => s"uint<$width>"
      case SIntType(width) => s"sint<$width>"
      case VecType(size, element) => s"vector<${dataType(element, nested = true)}, $size>"
      case BundleType(fields) => fields.reverse.map { case (name, child) =>
        s"${quote(name)}: ${dataType(child, nested = true)}"
      }.mkString("bundle<", ", ", ">")
    }
    if (nested) value else "!firrtl." + value
  }

  def signal(ref: SignalRef): String =
    s"{target = ${quote(ref.target)}, type = ${dataType(ref.tpe)}}"

  def operation(
    name: String,
    inputs: Vector[(String, IntentionType)] = Vector.empty,
    outputs: Vector[(String, IntentionType)] = Vector.empty,
    attrs: Vector[String] = Vector.empty,
    source: Option[SourceLoc] = None,
    indent: String = "  "
  ): String = {
    val lhs = if (outputs.isEmpty) "" else outputs.map(_._1).mkString(", ") + " = "
    val args = inputs.map(_._1).mkString(", ")
    val types = inputs.map(v => dataType(v._2)).mkString(", ")
    val results = outputs.map(v => dataType(v._2)).mkString(", ")
    val attrPart = if (attrs.isEmpty) "" else s" {${attrs.mkString(", ")}}"
    val loc = source.map(s => " " + location(s)).getOrElse("")
    s"""$indent$lhs"$name"($args)$attrPart : ($types) -> ($results)$loc"""
  }

  /** Write a captured callback's CHIRRTL source file and format its `intention.function` op. */
  def writeFunction(function: IntentionFunction, sourceDirectory: Path, indent: String = "    "): String = {
    Files.createDirectories(sourceDirectory)
    val file = sourceDirectory.resolve(s"function-${function.id.value}.chirrtl.fir")
    val contents = function.body.getBytes(UTF_8)
    require(!Files.exists(file) || java.util.Arrays.equals(Files.readAllBytes(file), contents),
      "conflicting Intention function")
    Files.write(file, contents)
    val attrs = Vector(
      attribute("sym_name", quote(s"function_${function.id.value}")),
      attribute("id", integer(function.id.value)),
      attribute("module_name", quote(function.module)),
      attribute("inputs", array(function.inputs.map(dataType(_)))),
      attribute("output", dataType(function.output)),
      attribute("source_file", quote(file.toAbsolutePath.toString))
    )
    s"""$indent"intention.function"() ({^bb0:}) {${attrs.mkString(", ")}} : () -> () ${location(function.source)}"""
  }

  def encode(entries: Vector[CapturedIntention], sourceDirectory: Path): String = {
    require(entries.map(_.id).distinct.size == entries.size, "duplicate Intention identity")
    Files.createDirectories(sourceDirectory)
    val body = entries.sortBy(_.id.value).map { entry =>
      entry.validateForExport()
      entry.encodeMLIR(sourceDirectory)
    }.mkString
    "module {\n" + body + "}\n"
  }

  def encode(session: IntentionSession, sourceDirectory: Path): String =
    encode(session.entries, sourceDirectory)
}

/** Resolve the firtool binary used by Intention compilation. */
private[IntentionModel] object IntentionCompiler {
  private[IntentionModel] lazy val binary: String = {
    val path = sys.env.getOrElse("INTENTION_FUNCTION_FIRTOOL", firtoolresolver.Resolve(
      chisel3.BuildInfo.firtoolVersion.get, true)
      .fold(message => throw new IllegalStateException(message), _.path.toString)
    )
    val version = os.proc(path, "--version").call().out.text()
    require(version.linesIterator.exists(_.matches("CIRCT firtool-1\\.62\\.1(?:[-+ ].*)?")),
      s"Intention compilation requires the CIRCT firtool-1.62.1 C++ backend: $path\n$version")
    path
  }
}

/** Complete Intention capture after wire lifting: lower captured callbacks, seal
  * pending domain models into their session, serialize capture.mlir, and attach
  * generic plus domain-contributed firtool options.
  */
class IntentionExportPhase extends Phase {
  override def prerequisites = Seq(Dependency[IntentionCapturePhase])
  override def optionalPrerequisiteOf = Seq(Dependency[circt.stage.phases.CIRCT])
  override def invalidates(a: Phase): Boolean = false

  override def transform(annotations: AnnotationSeq): AnnotationSeq = {
    val functions = annotations.collect { case a: IntentionFunctionCaptureAnnotation => a }
    val pending = annotations.collect { case a: IntentionPendingCaptureAnnotation => a }
    val unconsumedWiring = annotations.collect { case a: IntentionWiringAnnotation => a }
    val liftedAnchors = annotations.collect { case a: IntentionLiftedAnchorsAnnotation => a }
    val compilations = annotations.collect { case a: IntentionCompilationAnnotation => a }
    require(compilations.size <= 1, "Specify at most one IntentionCompilationAnnotation per elaboration")

    val hasCapturedArtifacts =
      unconsumedWiring.nonEmpty || liftedAnchors.nonEmpty || functions.nonEmpty || pending.nonEmpty
    if (hasCapturedArtifacts) {
      require(
        compilations.size == 1,
        "Captured Intention anchors, callbacks, or pending models require an exporting IntentionCompilationAnnotation"
      )
      val targetSession = compilations.head.session
      val capturedSessions =
        unconsumedWiring.flatMap(_.session) ++
          liftedAnchors.flatMap(_.sessions.flatten) ++
          functions.map(_.session) ++
          pending.map(_.session)
      require(
        capturedSessions.forall(_ eq targetSession),
        "Captured Intention anchors, callbacks, or pending models belong to a different IntentionSession than IntentionCompilationAnnotation"
      )
    }

    if (functions.nonEmpty) {
      val circuits = annotations.collect { case a: FirrtlCircuitAnnotation => a.circuit }
      require(circuits.size == 1, "Intention function capture requires one circuit")
      val modules = circuits.head.modules.map(m => m.name -> m).toMap
      functions.foreach { a =>
        val module = modules(a.module).asInstanceOf[firrtl.ir.Module]
        val original = firrtl.ir.Circuit(firrtl.ir.NoInfo, Seq(module), module.name).serialize
        a.session.recordFunction(IntentionFunction(a.id, a.module, a.source,
          a.inputs, a.output, original))
      }
    }

    val sealedAnnotations = annotations.flatMap {
      case _: IntentionFunctionCaptureAnnotation => Seq.empty
      case _: IntentionLiftedAnchorsAnnotation => Seq.empty
      case p: IntentionPendingCaptureAnnotation =>
        p.finish()
        Seq.empty
      case other => Seq(other)
    }

    if (hasCapturedArtifacts) {
      require(
        compilations.head.session.nonEmpty,
        "Captured Intention anchors or callbacks sealed zero entries into the exporting IntentionSession"
      )
      require(
        unconsumedWiring.isEmpty,
        "Unlifted IntentionWiringAnnotation reached IntentionExportPhase; run IntentionCapturePhase first"
      )
    }

    val hasBinary = sealedAnnotations.exists(_.isInstanceOf[FirtoolBinaryPath])
    sealedAnnotations.flatMap {
      case IntentionCompilationAnnotation(session, build, emitWhenEmpty) =>
        if (session.isEmpty && !emitWhenEmpty) Seq.empty
        else {
          val source = build.toAbsolutePath.resolve("intention-input")
          val input = source.resolve("capture.mlir")
          Files.createDirectories(source)
          Files.write(input, IntentionMLIR.encode(session, source).getBytes(UTF_8))
          val options = Seq(
            FirtoolOption(s"--intention-input=$input"),
            FirtoolOption(s"--intention-cpp-dir=${build.toAbsolutePath.resolve("generated-src/intention")}")
          ) ++ session.firtoolOptions
          val binary = if (hasBinary) Seq.empty else Seq(new FirtoolBinaryPath(IntentionCompiler.binary))
          options ++ binary :+ IntentionResultAnnotation(session.entries)
        }
      case other => Seq(other)
    }
  }
}

/** Domain-agnostic stage wrapper that binds one shared IntentionSession and
  * activates any domain scopes supplied in stage annotations.
  */
object IntentionStage {
  def withSession(annotations: AnnotationSeq)(run: AnnotationSeq => AnnotationSeq): AnnotationSeq = {
    require(
      IntentionSession.current.isEmpty,
      "Nested IntentionSession scopes are not allowed; use a single IntentionSession per elaboration"
    )
    val scopes = annotations.collect { case s: IntentionSessionScopeAnnotation => s }
    val duplicates = scopes.groupBy(_.domainKey).collect { case (key, list) if list.size > 1 => key }
    require(duplicates.isEmpty,
      s"Specify at most one backend per Intention domain: ${duplicates.mkString(", ")}")
    require(
      !annotations.exists(_.isInstanceOf[IntentionCompilationAnnotation]),
      "IntentionCompilationAnnotation is managed internally by XiangShanStage"
    )

    val build = annotations.collectFirst { case TargetDirAnnotation(path) => Paths.get(path) }
      .getOrElse(Paths.get("."))
    val session = new IntentionSession
    scopes.foreach(_.firtoolOptions.foreach(session.addFirtoolOption))

    val emitWhenEmpty = scopes.exists(_.enablesCompilation)
    val stripped = annotations.filterNot(_.isInstanceOf[IntentionSessionScopeAnnotation])
    val compilation = IntentionCompilationAnnotation(session, build, emitWhenEmpty = emitWhenEmpty)

    IntentionSession.withSession(session) { _ =>
      val execute = scopes.foldRight(() => run(stripped :+ compilation)) { (scope, next) =>
        () => scope.withScope(session)(next())
      }
      val output = execute()
      if ((session.nonEmpty || emitWhenEmpty) && !output.exists(_.isInstanceOf[IntentionResultAnnotation]))
        output :+ IntentionResultAnnotation(session.entries)
      else output
    }
  }

  /** Run XiangShanStage with arbitrary domain scopes and return all captured Intention entries. */
  def emit(
    generator: () => RawModule,
    buildDirectory: Path,
    scopes: Seq[IntentionSessionScopeAnnotation] = Seq.empty,
    extraAnnotations: AnnotationSeq = Seq.empty
  ): Vector[CapturedIntention] = {
    val build = buildDirectory.toAbsolutePath.normalize()
    val result = (new top.XiangShanStage).execute(
      Array("--target", "systemverilog", "--target-dir", build.toString),
      Seq(
        ChiselGeneratorAnnotation(generator),
        FirtoolOption("--split-verilog"),
        FirtoolOption(s"-o=${build.resolve("rtl")}")
      ) ++ scopes ++ extraAnnotations
    )
    result.collect { case IntentionResultAnnotation(entries) => entries }.flatten.toVector
  }
}
