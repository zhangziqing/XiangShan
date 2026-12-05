// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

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
