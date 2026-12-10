// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import org.json4s.DefaultFormats
import org.json4s.jackson.JsonMethods.parse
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

  private val bridges = scala.collection.mutable.Map.empty[IntentionBridgeRequest, IntentionBridge]
  def bridge(request: IntentionBridgeRequest): IntentionBridge = bridges.synchronized {
    val input = IntentionIRMLIR.bridge(request)
    bridges.getOrElseUpdate(request, temporary { directory =>
      val request = directory.resolve("request.mlir")
      Files.write(request, input.getBytes(UTF_8))
      val output = directory.resolve("output")
      compile(request, output)
      implicit val formats = DefaultFormats
      val summary = parse(new String(Files.readAllBytes(output.resolve("bridge.json")), UTF_8))
      val name = (summary \ "name").extract[String]
      val words = (summary \ "words").extract[Int]
      val fields = (summary \ "fields").children.map { field =>
        IntentionResultField((field \ "width").extract[Int], (field \ "offset").extract[Int])
      }.toVector
      require(fields.forall(f => f.width > 0 && f.offset >= 0 && f.end.toLong <= words.toLong * 64),
        "invalid CIRCT result range")
      IntentionBridge(name, new String(Files.readAllBytes(output.resolve(name + ".sv")), UTF_8), words, fields)
    })
  }
}
