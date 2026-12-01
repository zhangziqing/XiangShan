// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._

/** Replay captured circuits through the pinned CIRCT C++ compiler. */
object StorageFunctionArtifacts {
  private def remove(path: Path): Unit = if (Files.exists(path)) {
    val files = Files.walk(path)
    try files.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
    finally files.close()
  }

  def emit(functions: Vector[StorageFunctionDef], directory: Path): Unit = {
    val header = StorageFunctionCpp.header(functions)
    val ordered = functions.sortBy(_.id.value)
    // Finish compilation before replacing any artifacts from an earlier successful run.
    val compiled = ordered.map(f => f -> StorageFunctionCompiler.fromChirrtl(f.chirrtl))
    Files.createDirectories(directory)
    val keep = functions.map(_.id.value.toString).toSet
    val generated = """function-([0-9]+)\.(json|chirrtl\.fir|lowered\.fir)""".r
    val stream = Files.newDirectoryStream(directory, "function-*")
    try stream.iterator().asScala.foreach { path => path.getFileName.toString match {
      case generated(id, suffix) if !keep(id) || suffix != "chirrtl.fir" => Files.delete(path)
      case _ => ()
    }} finally stream.close()
    def write(name: String, value: String): Unit =
      Files.write(directory.resolve(name), value.getBytes(UTF_8))
    ordered.foreach(f => write(s"function-${f.id.value}.chirrtl.fir", f.chirrtl))
    val output = directory.resolve("storage_functions")
    remove(output)
    Files.deleteIfExists(directory.resolve("bits.hpp"))
    Seq("storage_functions.sv", "storage_functions.inc")
      .foreach(name => Files.deleteIfExists(directory.resolve(name)))
    if (functions.nonEmpty) {
      Files.createDirectories(output)
      compiled.foreach { case (f, source) =>
        Files.write(output.resolve(StorageFunctionCpp.fileName(f.id)), source.getBytes(UTF_8))
      }
      write("storage_functions.hpp", header)
    } else {
      Files.deleteIfExists(directory.resolve("storage_functions.hpp"))
    }
  }
}
