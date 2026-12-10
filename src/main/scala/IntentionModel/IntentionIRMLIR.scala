// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

private[IntentionModel] sealed trait IntentionBridgeRequest { def storage: Long }
private[IntentionModel] final case class ReadBridgeRequest(storage: Long, op: Long, width: Int)
  extends IntentionBridgeRequest
private[IntentionModel] final case class ReadFieldBridgeRequest(storage: Long, op: Long, width: Int)
  extends IntentionBridgeRequest
private[IntentionModel] final case class BatchBridgeRequest(storage: Long, widths: Vector[Int])
  extends IntentionBridgeRequest
private[IntentionModel] final case class QueryBridgeRequest(
  storage: Long, op: Long, function: Long, parameters: Vector[Int], results: Vector[Int], overflow: Boolean
) extends IntentionBridgeRequest
private[IntentionModel] final case class CycleBridgeRequest(
  storage: Long, ports: Vector[(String, Int)], guards: Vector[String]
) extends IntentionBridgeRequest

/** Serialize the existing boundary IR; callback computation stays in FIRRTL. */
object IntentionIRMLIR {
  private[IntentionModel] def quote(value: String): String = {
    val bytes = value.getBytes(UTF_8).map(_ & 255)
    "\"" + bytes.map { b =>
      if (b >= 32 && b < 127 && b != 34 && b != 92) b.toChar.toString
      else "\\" + f"$b%02X"
    }.mkString + "\""
  }
  private def array(values: Iterable[String]): String = values.mkString("[", ", ", "]")
  private[IntentionModel] def integers(values: Iterable[Long]): String =
    if (values.isEmpty) "array<i64>" else values.mkString("array<i64: ", ", ", ">")
  private def integer(value: Long): String = s"$value : i64"
  private def attribute(key: String, value: String): String = s"$key = $value"
  private def location(source: SourceLoc): String =
    s"loc(${quote(source.file)}:${source.line}:${source.column.getOrElse(0)})"
  private def path(steps: Vector[FieldStep]): String = array(steps.map {
    case BundleField(name) => quote(name)
    case VecElement(index) => integer(index)
  })
  private def dataType(tpe: IntentionType, nested: Boolean = false): String = {
    val value = tpe match {
      case UIntType(width) => s"uint<$width>"
      case SIntType(width) => s"sint<$width>"
      case VecType(size, element) => s"vector<${dataType(element, true)}, $size>"
      case BundleType(fields) => fields.reverse.map { case (name, child) =>
        s"${quote(name)}: ${dataType(child, true)}"
      }.mkString("bundle<", ", ", ">")
    }
    if (nested) value else "!firrtl." + value
  }
  private def signal(ref: SignalRef): String =
    s"{target = ${quote(ref.target)}, type = ${dataType(ref.tpe)}}"

  def encode(models: Vector[IntentionIR], sourceDirectory: Path): String = {
    require(models.map(_.id).distinct.size == models.size, "duplicate Storage identity")
    Files.createDirectories(sourceDirectory)
    "module {\n" + models.sortBy(_.id.value).map { ir =>
      IntentionIR.validateForExport(ir)
      val values = ir.values.map(v => v.id -> v).toMap
      val lines = scala.collection.mutable.ArrayBuffer.empty[String]
      ir.functions.foreach { function =>
        val file = sourceDirectory.resolve(s"function-${function.id.value}.chirrtl.fir")
        val contents = function.body.getBytes(UTF_8)
        require(!Files.exists(file) || java.util.Arrays.equals(Files.readAllBytes(file), contents),
          "conflicting global Storage function")
        Files.write(file, contents)
        val attrs = Vector(
          attribute("sym_name", quote(s"function_${function.id.value}")),
          attribute("id", integer(function.id.value)),
          attribute("module_name", quote(function.module)),
          attribute("inputs", array(function.inputs.map(l => dataType(l.`type`)))),
          attribute("output", dataType(function.output.`type`)),
          attribute("source_file", quote(file.toAbsolutePath.toString)))
        lines += s"    \"intention.function\"() ({^bb0:}) {${attrs.mkString(", ")}} : () -> () ${location(function.source)}"
      }
      def operation(name: String, inputs: Vector[ValueId], outputs: Vector[ValueId],
        attrs: Vector[String], source: Option[SourceLoc] = None): Unit = {
        val lhs = if (outputs.isEmpty) "" else outputs.map(v => s"%v${v.value}").mkString(", ") + " = "
        val args = inputs.map(v => s"%v${v.value}").mkString(", ")
        val types = inputs.map(v => dataType(values(v).tpe)).mkString(", ")
        val results = outputs.map(v => dataType(values(v).tpe)).mkString(", ")
        val loc = source.map(s => " " + location(s)).getOrElse("")
        lines += s"    $lhs\"intention.$name\"($args) {${attrs.mkString(", ")}} : ($types) -> ($results)$loc"
      }
      ir.values.foreach { value =>
        val id = Vector(attribute("id", integer(value.id.value)))
        value.binding match {
          case SignalValue(ref) =>
            operation("signal", Vector.empty, Vector(value.id), id :+ attribute("signal", signal(ref)))
          case ConstantValue(bits) =>
            operation("constant", Vector.empty, Vector(value.id),
              id :+ attribute("bits", s"$bits : i${EntryLayout.width(value.tpe)}"))
          case _: ReadResultValue => ()
        }
      }
      ir.operations.foreach { op =>
        def callback(id: FunctionId): String = attribute("callee", s"@function_${id.value}")
        def params(ps: Vector[Operand]): Vector[ValueId] = ps.map(_.value)
        def field(p: Vector[FieldStep]): String = attribute("field_path", path(p))
        val (name, inputs, outputs, extra) = op match {
          case ReadOp(_, _, index, result, _) =>
            ("read", Vector(index.value), Vector(result), Vector.empty[String])
          case ReadFieldOp(_, _, index, p, result, _) =>
            ("read_field", Vector(index.value), Vector(result), Vector(field(p)))
          case WriteOp(_, _, guard, index, value, _) =>
            ("write", Vector(guard.value, index.value, value.value), Vector.empty[ValueId], Vector.empty[String])
          case WriteFieldOp(_, _, guard, index, p, value, _) =>
            ("write_field", Vector(guard.value, index.value, value.value), Vector.empty[ValueId], Vector(field(p)))
          case UpdateOp(_, _, guard, f, ps, _) =>
            ("update", guard.value +: params(ps), Vector.empty[ValueId], Vector(callback(f)))
          case UpdateFieldOp(_, _, guard, p, f, ps, _) =>
            ("update_field", guard.value +: params(ps), Vector.empty[ValueId], Vector(callback(f), field(p)))
          case ForeachOp(_, _, f, ps, results, _) =>
            ("foreach", params(ps), results, Vector(callback(f)))
          case ForeachFieldOp(_, _, p, f, ps, results, _) =>
            ("foreach_field", params(ps), results, Vector(callback(f), field(p)))
          case CamWriteOp(_, _, guard, f, ps, p, value, _) =>
            ("cam_write", Vector(guard.value, value.value) ++ params(ps), Vector.empty[ValueId],
              Vector(callback(f), field(p.getOrElse(Vector.empty))))
          case CamQueryOp(_, _, query, f, ps, results, _, enabled) =>
            val (kind, hits) = query match {
              case AnyMatch => "AnyMatch" -> 0
              case HitVector => "HitVector" -> 0
              case HitIndices => "HitIndices" -> 0
              case ReadMatches(n) => "ReadMatches" -> n
            }
            ("cam_query", enabled.toVector.map(_.value) ++ params(ps), results,
              Vector(callback(f), attribute("query", quote(kind)), attribute("max_hits", integer(hits)),
                attribute("has_enable", enabled.nonEmpty.toString)))
        }
        val attrs = Vector(attribute("id", integer(op.id.value)), attribute("ordinal", integer(op.ordinal))) ++ extra
        val bindings = if (outputs.isEmpty) Vector.empty else Vector(
          attribute("result_ids", integers(outputs.map(_.value.toLong))),
          attribute("result_signals", array(outputs.map { id => values(id).binding match {
            case ReadResultValue(_, ref) => signal(ref)
            case _ => throw new IllegalArgumentException("result must have a hardware binding")
          } })))
        operation(name, inputs, outputs, attrs ++ bindings, Some(op.source))
      }
      val initial = ir.initial match {
        case UnspecifiedInitialState => Vector.empty[String]
        case FieldInitialState(entries) => entries.map { fields =>
          array(fields.map { field =>
            val width = EntryLayout.field(ir.entry, field.path)._3
            s"{path = ${path(field.path)}, value = ${field.value} : i$width}"
          })
        }
      }
      val attrs = Vector(
        attribute("sym_name", quote(s"storage_${ir.id.value}")),
        attribute("id", integer(ir.id.value)),
        attribute("entries", integer(ir.entries)), attribute("entry", dataType(ir.entry.`type`)),
        attribute("packing", quote(ir.entry.packing)), attribute("clock", signal(ir.clock)),
        attribute("reset", signal(ir.reset.signal)), attribute("synchronous", ir.reset.synchronous.toString),
        attribute("active_high", ir.reset.activeHigh.toString),
        attribute("initialized", (ir.initial != UnspecifiedInitialState).toString),
        attribute("initial", array(initial))) ++ ir.instancePath.map(p => attribute("instance_path", quote(p)))
      "  \"intention.storage\"() ({\n" + lines.mkString("\n") +
        s"\n  }) {${attrs.mkString(", ")}} : () -> ()\n"
    }.mkString + "}\n"
  }

  private[IntentionModel] def bridge(request: IntentionBridgeRequest): String = {
    val (name, attrs) = request match {
      case ReadBridgeRequest(storage, op, width) =>
        "bridge_read" -> Vector(attribute("storage", integer(storage)), attribute("op", integer(op)),
          attribute("width", integer(width)))
      case ReadFieldBridgeRequest(storage, op, width) =>
        "bridge_read_field" -> Vector(attribute("storage", integer(storage)), attribute("op", integer(op)),
          attribute("width", integer(width)))
      case BatchBridgeRequest(storage, widths) =>
        "bridge_batch" -> Vector(attribute("storage", integer(storage)),
          attribute("widths", integers(widths.map(_.toLong))))
      case QueryBridgeRequest(storage, op, function, parameters, results, overflow) =>
        "bridge_query" -> Vector(attribute("storage", integer(storage)), attribute("op", integer(op)),
          attribute("function", integer(function)), attribute("parameters", integers(parameters.map(_.toLong))),
          attribute("results", integers(results.map(_.toLong))), attribute("overflow", overflow.toString))
      case CycleBridgeRequest(storage, ports, guards) =>
        "bridge_cycle" -> Vector(attribute("storage", integer(storage)),
          attribute("ports", array(ports.map { case (port, bits) =>
            s"{name = ${quote(port)}, width = ${integer(bits)}}"
          })), attribute("guards", array(guards.map(quote))))
    }
    s"module {\n  \"intention.$name\"() {${attrs.mkString(", ")}} : () -> ()\n}\n"
  }
}
