// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

private[IntentionModel] final case class IntentionCompiledArtifacts(
  files: Vector[(String, String)]
)

private[IntentionModel] final case class IntentionBridge(
  name: String, source: String, words: Int, fields: Vector[IntentionResultField]
)

/** Requests to the pinned CIRCT Storage compiler. */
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

  private[IntentionModel] def request(input: ujson.Value): ujson.Value = {
    val options = if (sys.env.get("INTENTION_STORAGE_BITMAPS").contains("0"))
      Vector("--cpp-disable-filter") else Vector.empty
    val command = Vector(binary, "--emit-cpp", "--cpp-storage", "--disable-all-randomization") ++ options
    val result = os.proc(command).call(stdin = ujson.write(input), stderr = os.Pipe, check = false)
    require(result.exitCode == 0, s"CIRCT Storage compilation failed:\n${result.err.text()}")
    ujson.read(result.out.text())
  }

  private val bridges = scala.collection.mutable.Map.empty[String, IntentionBridge]
  def bridge(input: ujson.Value): IntentionBridge = bridges.synchronized {
    bridges.getOrElseUpdate(ujson.write(input), {
      val result = request(ujson.Obj("bridge" -> input))
      IntentionBridge(result("name").str, result("source").str, result("words").num.toInt,
        result("fields").arr.toVector.map(f => IntentionResultField(f("width").num.toInt, f("offset").num.toInt)))
    })
  }
}
