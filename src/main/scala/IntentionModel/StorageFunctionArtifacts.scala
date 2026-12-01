// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal

/** Replay captured circuits through the pinned CIRCT C++ compiler. */
object StorageFunctionArtifacts {
  private val generated = """function-([0-9]+)\.(json|chirrtl\.fir|lowered\.fir)""".r
  private val legacy = Vector("bits.hpp", "storage_functions.sv", "storage_functions.inc")

  private def remove(path: Path): Unit = if (Files.exists(path)) {
    val files = Files.walk(path)
    try files.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
    finally files.close()
  }

  private def artifacts(functions: Vector[StorageFunctionDef]): Vector[(String, String)] = {
    val header = StorageFunctionCpp.header(functions)
    val bodies = functions.sortBy(_.id.value).flatMap { f =>
      val source = try StorageFunctionCompiler.fromChirrtl(f.chirrtl) catch {
        case NonFatal(error) => throw new IllegalArgumentException(
          s"Cannot compile Storage function ${f.id.value} (${f.module}) at ${f.source.file}:${f.source.line}", error)
      }
      Vector(s"function-${f.id.value}.chirrtl.fir" -> f.chirrtl,
        s"storage_functions/${StorageFunctionCpp.fileName(f.id)}" -> source)
    }
    bodies ++ (if (functions.nonEmpty) Vector("storage_functions.hpp" -> header) else Vector.empty)
  }

  def emit(functions: Vector[StorageFunctionDef], directory: Path): Unit = {
    // Finish compilation before replacing any artifacts from an earlier successful run.
    val expected = artifacts(functions)
    Files.createDirectories(directory)
    val keep = functions.map(_.id.value.toString).toSet
    val stream = Files.newDirectoryStream(directory, "function-*")
    try stream.iterator().asScala.foreach { path => path.getFileName.toString match {
      case generated(id, suffix) if !keep(id) || suffix != "chirrtl.fir" => Files.delete(path)
      case _ => ()
    }} finally stream.close()
    val output = directory.resolve("storage_functions")
    remove(output)
    legacy.foreach(name => Files.deleteIfExists(directory.resolve(name)))
    if (functions.isEmpty) Files.deleteIfExists(directory.resolve("storage_functions.hpp"))
    expected.foreach { case (name, value) =>
      val file = directory.resolve(name)
      Files.createDirectories(file.getParent)
      Files.write(file, value.getBytes(UTF_8))
    }
  }

  def check(functions: Vector[StorageFunctionDef], directory: Path): Unit = {
    val expected = artifacts(functions)
    expected.foreach { case (name, value) =>
      val file = directory.resolve(name)
      require(Files.isRegularFile(file) && new String(Files.readAllBytes(file), UTF_8) == value,
        s"generated Storage function artifact is stale: $name")
    }
    val absent = legacy ++ (if (functions.isEmpty) Vector("storage_functions.hpp") else Vector.empty)
    absent.foreach(name => require(!Files.exists(directory.resolve(name)), s"obsolete Storage artifact: $name"))
    val names = expected.map(_._1).toSet
    val stream = Files.newDirectoryStream(directory, "function-*")
    try stream.iterator().asScala.foreach { file => file.getFileName.toString match {
      case name @ generated(_, _) => require(names(name), s"obsolete Storage function artifact: $name")
      case _ => ()
    }} finally stream.close()
    val output = directory.resolve("storage_functions")
    if (Files.exists(output)) {
      val files = Files.walk(output)
      val actual = try files.iterator().asScala.filter(Files.isRegularFile(_))
        .map(directory.relativize(_).toString).toSet finally files.close()
      require(actual == names.filter(_.startsWith("storage_functions/")),
        "unexpected generated Storage function sources")
    }
  }
}
