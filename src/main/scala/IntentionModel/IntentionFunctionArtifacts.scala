// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters._

/** Submit complete captured programs and publish only successful backend bundles. */
object IntentionFunctionArtifacts {
  private val generated = ("(?:function-[0-9]+\\.chirrtl\\.fir|" +
    "storage_layout_[0-9]+\\.hpp|storage-[0-9]+\\.json|storage_functions\\.hpp|" +
    "storage_dpi\\.cpp|storage\\.hpp|Storage(?:ReadBridge_[0-9]+_[0-9]+|ReadBatchBridge_[0-9]+|CycleBridge_[0-9]+|FunctionQuery_[0-9]+_[0-9]+_fn_[0-9]+)\\.sv|storage_functions/.*)").r

  private val obsolete = "storage-layout-[0-9]+\\.fir".r

  private[IntentionModel] def compile(models: Vector[IntentionIR]): IntentionCompiledArtifacts =
    compileDescriptors(ujson.Arr.from(models.sortBy(_.id.value).map(ir => ujson.read(IntentionIRJson.encode(ir)))))

  private[IntentionModel] def compileDescriptors(input: ujson.Value): IntentionCompiledArtifacts = {
    val files = IntentionFunctionCompiler.request("", input)("files").obj.toVector
      .map { case (name, source) => name -> source.str }.sortBy(_._1)
    files.foreach { case (name, _) =>
      val path = Paths.get(name)
      require(!path.isAbsolute && path.normalize() == path && !path.startsWith("..") &&
        generated.pattern.matcher(name).matches(), s"invalid CIRCT artifact path: $name")
    }
    IntentionCompiledArtifacts(files)
  }

  private def existing(directory: Path): Vector[Path] = {
    if (!Files.exists(directory)) return Vector.empty
    val stream = Files.walk(directory)
    try stream.iterator().asScala.filter(Files.isRegularFile(_)).filter(file =>
      (generated.pattern.matcher(directory.relativize(file).toString).matches() ||
        obsolete.pattern.matcher(directory.relativize(file).toString).matches())).toVector
    finally stream.close()
  }

  private[IntentionModel] def emit(compiled: IntentionCompiledArtifacts, directory: Path): Unit = {
    // Compilation has finished before any earlier successful artifact is replaced.
    Files.createDirectories(directory)
    val names = compiled.files.map(_._1).toSet
    existing(directory).filterNot(p => names(directory.relativize(p).toString)).foreach(Files.delete(_))
    compiled.files.foreach { case (name, value) =>
      val file = directory.resolve(name)
      Files.createDirectories(file.getParent)
      Files.write(file, value.getBytes(UTF_8))
    }
  }

  private[IntentionModel] def check(compiled: IntentionCompiledArtifacts, directory: Path): Unit = {
    compiled.files.foreach { case (name, value) =>
      val file = directory.resolve(name)
      require(Files.isRegularFile(file) && new String(Files.readAllBytes(file), UTF_8) == value,
        s"generated CIRCT Storage artifact is stale: $name")
    }
    require(existing(directory).map(directory.relativize(_).toString).toSet == compiled.files.map(_._1).toSet,
      "unexpected generated Storage artifacts")
  }
}
