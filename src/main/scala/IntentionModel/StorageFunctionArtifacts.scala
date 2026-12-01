// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters._
import scala.sys.process.{Process, ProcessLogger}

/** Replay captured circuits through the standard CIRCT and Verilator compilers. */
object StorageFunctionArtifacts {
  private def remove(path: Path): Unit = if (Files.exists(path)) {
    val files = Files.walk(path)
    try files.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
    finally files.close()
  }

  def emit(functions: Vector[StorageFunctionDef], directory: Path): Unit = {
    val header = StorageFunctionCpp.header(functions)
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
    val ordered = functions.sortBy(_.id.value)
    ordered.foreach(f => write(s"function-${f.id.value}.chirrtl.fir", f.chirrtl))
    val output = directory.resolve("storage_functions")
    remove(output)
    Files.deleteIfExists(directory.resolve("bits.hpp"))
    if (functions.nonEmpty) {
      val bodies = ordered.map(f => if (f.systemVerilog.nonEmpty) f.systemVerilog
        else StorageFunctionCompiler.fromChirrtl(f.chirrtl)).mkString("\n")
      write("storage_functions.sv", bodies)
      val sources = ordered.flatMap { f =>
        val compiled = output.resolve(StorageFunctionCpp.directory(f.id))
        Files.createDirectories(compiled)
        val log = new java.lang.StringBuffer
        val status = Process(Seq("verilator", "--cc", "--no-timing", "--threads", "1",
          "--prefix", StorageFunctionCpp.prefix(f.id), "--top-module", f.module,
          "--Mdir", compiled.toAbsolutePath.toString, directory.resolve("storage_functions.sv").toAbsolutePath.toString))
          .!(ProcessLogger(line => log.append(line).append('\n'), line => log.append(line).append('\n')))
        require(status == 0, s"Verilator failed for Storage function ${f.id.value}:\n$log")
        val files = Files.newDirectoryStream(compiled, "*.cpp")
        try files.iterator().asScala.toVector.sortBy(_.getFileName.toString).map { file =>
          // Multiple scalar models share the DPI translation unit, so use ordinary headers.
          val prefix = StorageFunctionCpp.prefix(f.id)
          val source = new String(Files.readAllBytes(file), UTF_8)
          val includes = s"#include \"${prefix}__Syms.h\"\n#include \"$prefix.h\""
          Files.write(file, source.replace(s"#include \"${prefix}__pch.h\"", includes).getBytes(UTF_8))
          s"#include \"${directory.relativize(file).toString}\""
        } finally files.close()
      }
      write("storage_functions.hpp", header)
      write("storage_functions.inc", sources.mkString("\n") + "\n")
    } else {
      Seq("storage_functions.hpp", "storage_functions.inc", "storage_functions.sv")
        .foreach(name => Files.deleteIfExists(directory.resolve(name)))
    }
  }
}
