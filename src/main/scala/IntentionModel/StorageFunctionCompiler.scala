// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import firrtl.{ir => F}

/** Validate captured functions, then compile them with the pinned CIRCT C++ backend. */
private[IntentionModel] object StorageFunctionCompiler {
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

  def fromChirrtl(source: String): String = {
    val result = os.proc(binary, "-format=fir", "--emit-cpp", "--disable-all-randomization")
      .call(stdin = source, check = false)
    require(result.exitCode == 0,
      s"Storage C++ compilation failed. Set INTENTION_FUNCTION_FIRTOOL to the patched " +
        s"firtool-1.62.1 binary with --emit-cpp support.\n${result.err.text()}")
    result.out.text()
  }

  /** Column access and predicate analysis use the same complete Entry layout.
    * INTENTION_STORAGE_BITMAPS=0 retains ordinary C++ scalar generation for
    * comparison or use with the earlier scalar-only compiler. An unsupported
    * decomposition reported by the compiler also retains the original scan;
    * malformed metadata and compilation failures remain errors.
    */
  def compile(f: StorageFunctionDef, predicate: Boolean): StorageCompiledFunction = {
    if (sys.env.get("INTENTION_STORAGE_BITMAPS").contains("0"))
      return StorageCompiledFunction(f, fromChirrtl(f.chirrtl))
    if (predicate) require(f.output.shape == UIntType(1), "CAM predicate must return one bit")
    val temporary = os.temp.dir(prefix = "intention-predicate-")
    try {
      val plan = temporary / "predicate.json"
      val layout = temporary / "layout.json"
      os.write(layout, ujson.write(StoragePredicatePlan.layout(f)))
      val predicateOptions = if (predicate)
        Vector("--cpp-predicate-entry=0", s"--cpp-predicate-plan=$plan") else Vector.empty
      val command = Vector(binary, "-format=fir", "--emit-cpp", "--disable-all-randomization",
        s"--cpp-entry-layout=$layout") ++ predicateOptions
      val result = os.proc(command).call(stdin = f.chirrtl, check = false)
      require(result.exitCode == 0, s"Storage column compilation failed:\n${result.err.text()}")
      val metadata = if (predicate) Some(os.read(plan)) else None
      StorageCompiledFunction(f, result.out.text(), metadata.flatMap(StoragePredicatePlan.decode(f, _)),
        metadata, columns = true)
    } finally os.remove.all(temporary)
  }

  private def unsupported(value: Any): Nothing =
    throw new IllegalArgumentException(s"unsupported pure function hardware: $value")

  private def dataType(t: F.Type): Unit = t match {
    case _: F.UIntType | _: F.SIntType | F.UnknownType => ()
    case F.BundleType(fields) => fields.foreach { f =>
      require(f.flip == F.Default, "function aggregates must be passive")
      dataType(f.tpe)
    }
    case F.VectorType(child, _) => dataType(child)
    case other => unsupported(other)
  }
  private def expression(e: F.Expression): Unit = e match {
    case _: F.Reference | _: F.UIntLiteral | _: F.SIntLiteral => ()
    case F.SubField(e, _, _) => expression(e)
    case F.SubIndex(e, _, _) => expression(e)
    case F.SubAccess(e, i, _) => expression(e); expression(i)
    case F.DoPrim(_, args, _, _) => args.foreach(expression)
    case F.Mux(c, t, f, _) => expression(c); expression(t); expression(f)
    case other => unsupported(other.serialize)
  }
  private def statement(s: F.Statement): Unit = s match {
    case F.Block(ss) => ss.foreach(statement)
    case F.DefWire(_, _, t) => dataType(t)
    case F.DefNode(_, _, e) => expression(e)
    case F.Connect(_, lhs, rhs) => expression(lhs); expression(rhs)
    case F.Conditionally(_, c, t, f) => expression(c); statement(t); statement(f)
    case F.EmptyStmt => ()
    case other => unsupported(other.serialize)
  }

  def validate(module: F.Module): Unit = {
    module.ports.foreach(p => dataType(p.tpe))
    statement(module.body)
  }
}
