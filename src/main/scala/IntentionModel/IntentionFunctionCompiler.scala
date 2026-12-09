// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._

private[IntentionModel] final case class IntentionCompiledArtifacts(
  files: Vector[(String, String)]
)

private[IntentionModel] final case class IntentionBridge(
  name: String, source: String, words: Int, fields: Vector[IntentionResultField]
)

/** Compile the existing capture contract through its MLIR representation. */
private[IntentionModel] object IntentionFunctionCompiler {
  private lazy val binary: String = {
    val path = sys.env.getOrElse("INTENTION_FUNCTION_FIRTOOL", firtoolresolver.Resolve(
      chisel3.BuildInfo.firtoolVersion.get, true)
      .fold(message => throw new IllegalStateException(message), _.path.toString)
    )
    val version = os.proc(path, "--version").call().out.text()
    require(version.linesIterator.exists(_.matches("CIRCT firtool-1\\.62\\.1(?:[-+ ].*)?")),
      s"Storage functions require the CIRCT firtool-1.62.1 C++ backend: $path\n$version")
    path
  }

  private[IntentionModel] def temporary[A](use: Path => A): A = {
    val directory = Files.createTempDirectory("intention-compile-")
    try use(directory)
    finally {
      val stream = Files.walk(directory)
      val files = try stream.iterator().asScala.toVector finally stream.close()
      files.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
    }
  }

  private[IntentionModel] def compile(input: Path, output: Path): Unit = {
    val options = if (sys.env.get("INTENTION_STORAGE_BITMAPS").contains("0"))
      Vector("--cpp-disable-filter") else Vector.empty
    val command = Vector(binary, "--emit-cpp", "--cpp-storage",
      s"--cpp-storage-dir=${output.toAbsolutePath}", "--disable-all-randomization",
      input.toAbsolutePath.toString) ++ options
    val result = os.proc(command).call(stderr = os.Pipe, check = false)
    require(result.exitCode == 0, s"CIRCT Intention compilation failed:\n${result.err.text()}")
  }

  private val bridges = scala.collection.mutable.Map.empty[String, IntentionBridge]
  def bridge(kind: String, storage: Long, op: Long = 0, function: Long = 0,
    width: Int = 0, count: Int = 0, parameters: Vector[Int] = Vector.empty,
    results: Vector[Int] = Vector.empty, ports: Vector[(String, Int)] = Vector.empty,
    guards: Vector[String] = Vector.empty, overflow: Boolean = false): IntentionBridge = bridges.synchronized {
    val input = IntentionIRMLIR.bridge(kind, storage, op, function, width, count,
      parameters, results, ports, guards, overflow)
    bridges.getOrElseUpdate(input, temporary { directory =>
      val request = directory.resolve("request.mlir")
      Files.write(request, input.getBytes(UTF_8))
      val output = directory.resolve("output")
      compile(request, output)
      val metadata = new String(Files.readAllBytes(output.resolve("bridge.mlir")), UTF_8)
      // Only read the fixed, compiler-owned bridge summary, not arbitrary MLIR.
      def matched(pattern: String): scala.util.matching.Regex.Match =
        pattern.r.findFirstMatchIn(metadata).getOrElse(
          throw new IllegalArgumentException("invalid CIRCT bridge summary"))
      def array(name: String): Vector[Int] = {
        val contents = Option(matched(s"\\b$name = array<i64(?:: ([^>]*))?>").group(1)).getOrElse("")
        if (contents.isEmpty) Vector.empty else contents.split(",").toVector.map(_.trim.toInt)
      }
      val name = matched("\\bname = \"([A-Za-z_][A-Za-z_0-9]*)\"").group(1)
      val words = matched("\\bwords = ([0-9]+) : i64").group(1).toInt
      val widths = array("field_widths")
      val offsets = array("field_offsets")
      require(widths.size == offsets.size, "invalid CIRCT result packing")
      val fields = widths.zip(offsets).map { case (bits, offset) => IntentionResultField(bits, offset) }
      require(fields.forall(f => f.width > 0 && f.offset >= 0 && f.end.toLong <= words.toLong * 64),
        "invalid CIRCT result range")
      IntentionBridge(name, new String(Files.readAllBytes(output.resolve(name + ".sv")), UTF_8), words, fields)
    })
  }
}
