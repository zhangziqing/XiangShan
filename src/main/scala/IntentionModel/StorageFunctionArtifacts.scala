// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal

/** Replay captured circuits through the pinned CIRCT C++ compiler. */
object StorageFunctionArtifacts {
  private val generated = """function-([0-9]+)\.chirrtl\.fir""".r

  private def remove(path: Path): Unit = if (Files.exists(path)) {
    val files = Files.walk(path)
    try files.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
    finally files.close()
  }

  private[IntentionModel] def compile(models: Vector[StorageIR]): StorageCompiledArtifacts = {
    val predicates = models.flatMap(_.operations.collect {
      case q: CamQueryOp => q.predicate
      case w: CamWriteOp => w.predicate
    }).toSet
    val functions = StorageDPIEmitter.functionDefinitions(models).map { f =>
      StorageFunctionCpp.requireSignature(f)
      try StorageFunctionCompiler.compile(f, predicates(f.id)) catch {
        case NonFatal(error) => throw new IllegalArgumentException(
          s"Cannot compile Storage function ${f.id.value} (${f.module}) at ${f.source.file}:${f.source.line}", error)
      }
    }
    StorageCompiledArtifacts(functions, models.sortBy(_.id.value).map(StorageFunctionCompiler.layout))
  }

  private def artifacts(compiled: StorageCompiledArtifacts): Vector[(String, String)] = {
    val functions = compiled.functions.map(_.definition)
    val header = StorageFunctionCpp.header(functions,
      compiled.functions.filter(_.predicate).map(_.definition.id).toSet)
    val bodies = compiled.functions.sortBy(_.definition.id.value).flatMap { c =>
      val f = c.definition
      Vector(s"function-${f.id.value}.chirrtl.fir" -> f.chirrtl,
        s"storage_functions/${StorageFunctionCpp.fileName(f.id)}" -> c.source)
    }
    bodies ++ compiled.layouts.flatMap(l => Vector(
      s"storage-layout-${l.id.value}.fir" -> l.context, StorageLayoutContext.header(l.id) -> l.source)) ++
      (if (functions.nonEmpty) Vector("storage_functions.hpp" -> header) else Vector.empty)
  }

  private[IntentionModel] def emit(compiled: StorageCompiledArtifacts, directory: Path): Unit = {
    // Finish compilation before replacing any artifacts from an earlier successful run.
    val expected = artifacts(compiled)
    val functions = compiled.functions.map(_.definition)
    Files.createDirectories(directory)
    val keep = functions.map(_.id.value.toString).toSet
    val stream = Files.newDirectoryStream(directory, "function-*")
    try stream.iterator().asScala.foreach { path => path.getFileName.toString match {
      case generated(id) if !keep(id) => Files.delete(path)
      case _ => ()
    }} finally stream.close()
    val output = directory.resolve("storage_functions")
    remove(output)
    val keepLayouts = expected.map(_._1).toSet
    Seq("storage-layout-*.fir", "storage_layout_*.hpp").foreach { pattern =>
      val old = Files.newDirectoryStream(directory, pattern)
      try old.iterator().asScala.filterNot(p => keepLayouts(p.getFileName.toString)).foreach(Files.delete(_))
      finally old.close()
    }
    if (functions.isEmpty) Files.deleteIfExists(directory.resolve("storage_functions.hpp"))
    expected.foreach { case (name, value) =>
      val file = directory.resolve(name)
      Files.createDirectories(file.getParent)
      Files.write(file, value.getBytes(UTF_8))
    }
  }

  private[IntentionModel] def check(compiled: StorageCompiledArtifacts, directory: Path): Unit = {
    val expected = artifacts(compiled)
    val functions = compiled.functions.map(_.definition)
    expected.foreach { case (name, value) =>
      val file = directory.resolve(name)
      require(Files.isRegularFile(file) && new String(Files.readAllBytes(file), UTF_8) == value,
        s"generated Storage function artifact is stale: $name")
    }
    if (functions.isEmpty) require(!Files.exists(directory.resolve("storage_functions.hpp")),
      "unexpected Storage function header")
    val names = expected.map(_._1).toSet
    val stream = Files.newDirectoryStream(directory, "function-*")
    try stream.iterator().asScala.foreach { file => file.getFileName.toString match {
      case name @ generated(_) => require(names(name), s"unexpected Storage function artifact: $name")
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
