// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import firrtl.{ir => F}

private[IntentionModel] final case class StorageCompiledFunction(
  definition: StorageFunctionDef, source: String, predicate: Boolean
)
private[IntentionModel] final case class StorageCompiledLayout(id: StorageId, context: String, source: String)
private[IntentionModel] final case class StorageCompiledArtifacts(
  functions: Vector[StorageCompiledFunction], layouts: Vector[StorageCompiledLayout]
)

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

  /** Compile the contract once. Filtering and scan fallback stay in generated C++. */
  def layout(ir: StorageIR): StorageCompiledLayout = {
    val context = StorageLayoutContext(ir)
    val result = os.proc(binary, "-format=fir", "--emit-cpp", "--cpp-storage-layout")
      .call(stdin = context, check = false)
    require(result.exitCode == 0, s"Storage layout compilation failed:\n${result.err.text()}")
    StorageCompiledLayout(ir.id, context, result.out.text())
  }

  def compile(f: StorageFunctionDef, predicate: Boolean): StorageCompiledFunction = {
    if (predicate) require(f.output.shape == UIntType(1), "CAM predicate must return one bit")
    val options = if (!predicate) Vector.empty else Vector("--cpp-predicate") ++
      (if (sys.env.get("INTENTION_STORAGE_BITMAPS").contains("0")) Vector("--cpp-disable-filter")
       else Vector.empty)
    val command = Vector(binary, "-format=fir", "--emit-cpp", "--disable-all-randomization") ++ options
    val result = os.proc(command).call(stdin = f.chirrtl, check = false)
    require(result.exitCode == 0, s"Storage function compilation failed:\n${result.err.text()}")
    StorageCompiledFunction(f, result.out.text(), predicate)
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
