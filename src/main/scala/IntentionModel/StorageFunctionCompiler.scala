// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import firrtl.{ir => F}

private[IntentionModel] final case class StorageCompiledFunction(
  definition: StorageFunctionDef, source: String, predicate: Boolean
)
private[IntentionModel] final case class StorageCompiledLayout(id: StorageId, context: String, source: String)
private[IntentionModel] final case class StorageCompiledArtifacts(
  files: Vector[(String, String)]
)

private[IntentionModel] final case class StorageBridgeABI(
  name: String, source: String, words: Int, fields: Vector[StorageQueryField]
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

  private[IntentionModel] def request(mode: String, input: ujson.Value): ujson.Value = {
    val options = if (mode.isEmpty && sys.env.get("INTENTION_STORAGE_BITMAPS").contains("0"))
      Vector("--cpp-disable-filter") else Vector.empty
    val command = Vector(binary, "--emit-cpp", s"--cpp-storage$mode", "--disable-all-randomization") ++ options
    val result = os.proc(command).call(stdin = ujson.write(input), stderr = os.Pipe, check = false)
    require(result.exitCode == 0, s"CIRCT Storage compilation failed:\n${result.err.text()}")
    ujson.read(result.out.text())
  }

  private val bridges = scala.collection.mutable.Map.empty[String, StorageBridgeABI]
  def bridge(input: ujson.Value): StorageBridgeABI = bridges.synchronized {
    bridges.getOrElseUpdate(ujson.write(input), {
      val result = request("-abi", input)
      StorageBridgeABI(result("name").str, result("source").str, result("words").num.toInt,
        result("fields").arr.toVector.map(f => StorageQueryField(f("width").num.toInt, f("offset").num.toInt)))
    })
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

/** Translate sealed Storage operations into a bounded FIRRTL context. This is
  * semantic IR transport: field access summaries and physical layouts are
  * computed by CIRCT, together with the original captured function bodies.
  */
private[IntentionModel] object StorageLayoutContext {
  def name(id: StorageId): String = s"Storage_${id.value}"
  def header(id: StorageId): String = s"storage_layout_${id.value}.hpp"
  private def tpe(t: StorageType): String = t match {
    case UIntType(w) => s"UInt<$w>"
    case SIntType(w) => s"SInt<$w>"
    case BundleType(fields) => fields.reverse.map { case (n, t) => s"$n : ${tpe(t)}" }.mkString("{ ", ", ", " }")
    case VecType(n, child) => s"${tpe(child)}[$n]"
  }
  private def path(steps: Vector[FieldStep]): String = steps.map {
    case BundleField(n) => s".$n"
    case VecElement(i) => s"[$i]"
  }.mkString
  def apply(ir: StorageIR): String = {
    val entry = tpe(ir.entry.shape)
    def write(label: String, selected: Vector[FieldStep], value: String, valueType: Option[StorageType]): String = {
      val ports = valueType.map(t => s"    input value : ${tpe(t)}\n").getOrElse("")
      s"""  module StorageWrite_${ir.id.value}_$label :
         |    input argument_0 : $entry
         |    input guard : UInt<1>
         |$ports    output result : $entry
         |    connect result, argument_0
         |    when guard :
         |      connect result${path(selected)}, $value
         |""".stripMargin
    }
    val operations = ir.operations.flatMap {
      case ReadOp(id, _, _, _, _) => Some(s"""  module StorageRead_${ir.id.value}_${id.value} :
        |    input argument_0 : $entry
        |    output result : $entry
        |    connect result, argument_0
        |""".stripMargin)
      case WriteOp(id, _, _, _, _, _) => Some(write(id.value.toString, Vector.empty, "value", Some(ir.entry.shape)))
      case WriteFieldOp(id, _, _, _, field, _, _) =>
        Some(write(id.value.toString, field, "value", Some(StorageLayout.field(ir.entry, field)._1)))
      case CamWriteOp(id, _, _, _, _, field, _, _) =>
        val selected = field.getOrElse(Vector.empty)
        Some(write(id.value.toString, selected, "value", Some(StorageLayout.field(ir.entry, selected)._1)))
      case _ => None
    }
    val reset = ir.initial match {
      case FieldInitialState(entries) => entries.zipWithIndex.flatMap { case (fields, index) =>
        fields.zipWithIndex.map { case (field, j) =>
          val (shape, _, width) = StorageLayout.field(ir.entry, field.path)
          val bits = s"UInt<$width>(${field.value})"
          val value = shape match { case _: SIntType => s"asSInt($bits)"; case _ => bits }
          write(s"reset_${index}_$j", field.path, value, None)
        }
      }
      case UnspecifiedInitialState => Vector.empty
    }
    val predicates = ir.operations.collect {
      case op: CamQueryOp => op.predicate
      case op: CamWriteOp => op.predicate
    }.toSet
    val functions = ir.functions.sortBy(_.id.value).map { f =>
      val body = f.chirrtl.linesIterator.dropWhile(line => !line.trim.startsWith("module ")).mkString("\n")
      if (predicates(f.id)) body.replace(s"module ${f.module} :", s"module StoragePredicate_${f.id.value} :") else body
    }
    s"""FIRRTL version 3.3.0
       |circuit ${name(ir.id)} :
       |  module ${name(ir.id)} :
       |    input argument_0 : $entry
       |""".stripMargin + (operations ++ reset ++ functions).mkString("\n") + "\n"
  }
}

/** Explicit little-word-order transport; native C++ struct padding is never ABI. */
private[IntentionModel] object StorageWordPacking {
  final case class Word(name: String, value: String, width: Int)
  def words(width: Int): Int = { require(width > 0); (width + 63) / 64 }
  def expand(arguments: Vector[(String, Int)]): Vector[Word] = arguments.flatMap { case (name, width) =>
    require(width > 0, "transport width must be positive")
    if (width <= 64) Vector(Word(name, name, width))
    else (0 until words(width)).map { i =>
      val size = math.min(64, width - i * 64)
      Word(s"${name}_word_$i", s"$name[${i * 64 + size - 1}:${i * 64}]", size)
    }.toVector
  }
  def cppArguments(arguments: Vector[(String, Int)]): String = expand(arguments).map { word =>
    s", ${if (word.width == 1) "svBit" else "unsigned long long"} ${word.name}"
  }.mkString
  def aliases(arguments: Vector[(String, Int)]): String = arguments.collect {
    case (name, width) if width > 64 =>
      val values = (0 until words(width)).map(i => s"${name}_word_$i").mkString(", ")
      s"const auto $name = intention::Bits<$width>::from_words(std::array<std::uint64_t, ${words(width)}>{{$values}});"
  }.mkString("\n")
  def svArguments(arguments: Vector[(String, Int)]): String = expand(arguments).map { word =>
    s", input ${if (word.width == 1) "bit" else "longint unsigned"} ${word.name}"
  }.mkString
  def svValues(arguments: Vector[(String, Int)]): String = expand(arguments).map { word =>
    if (word.width == 1) s", ${word.value}" else s", 64'(${word.value})"
  }.mkString
  def constant(bits: BigInt, width: Int): String = {
    require(bits >= 0 && bits <= StorageLayout.mask(width), "constant does not fit transport width")
    if (width <= 64) s"UINT64_C(0x${bits.toString(16)})"
    else {
      val parts = (0 until words(width)).map(i => s"UINT64_C(0x${((bits >> (64 * i)) & StorageLayout.mask(64)).toString(16)})")
      s"intention::Bits<$width>::from_words(std::array<std::uint64_t, ${words(width)}>{{${parts.mkString(", ")}}})"
    }
  }
}
