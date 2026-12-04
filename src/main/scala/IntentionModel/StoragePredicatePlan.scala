// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

/** Compiler-derived facts, regenerated from CHIRRTL and the complete field layout.
  * Fields are logical leaf IDs. Their columns are the Storage state itself.
  */
private[IntentionModel] final case class StoragePredicatePlan(fields: Vector[Int], queryCount: Int)
private[IntentionModel] final case class StorageCompiledFunction(
  definition: StorageFunctionDef, source: String,
  plan: Option[StoragePredicatePlan] = None, planJson: Option[String] = None,
  columns: Boolean = false
)

private[IntentionModel] object StoragePredicatePlan {
  def layout(f: StorageFunctionDef): ujson.Value = ujson.Obj(
    "version" -> 1, "packing" -> "lsb-first", "input_width" -> f.inputs.head.totalWidth,
    "fields" -> ujson.Arr.from(f.inputs.head.leaves.zipWithIndex.map { case (leaf, id) =>
      ujson.Obj("id" -> id, "offset" -> leaf.offset, "width" -> leaf.width,
        "signed" -> leaf.signed, "path" -> ujson.Arr.from(leaf.path.map {
          case BundleField(name) => ujson.Obj("field" -> name)
          case VecElement(index) => ujson.Obj("index" -> index)
        }))
    })
  )
  private def integer(value: ujson.Value): Int = {
    require(value.num.isValidInt, "predicate metadata requires an integer")
    value.num.toInt
  }

  def decode(f: StorageFunctionDef, text: String): Option[StoragePredicatePlan] = {
    val json = ujson.read(text)
    require(integer(json("version")) == 2, "unsupported predicate plan version")
    require(json("layout") == layout(f), "predicate column layout mismatch")
    require(json("columns").str == s"columns_${f.module}", "predicate column symbol mismatch")
    require(json("module").str == f.module, "predicate module mismatch")
    require(integer(json("entry_input")) == 0, "predicate Entry argument mismatch")
    require(json("input_widths").arr.map(integer).toVector == f.inputs.map(_.totalWidth),
      "predicate input widths mismatch")
    val fields = json("fields").arr.map(integer).toVector
    val eligible = f.inputs.head.leaves.zipWithIndex.collect { case (leaf, i) if leaf.width == 1 => i }.toSet
    require(fields == fields.distinct.sorted && fields.forall(eligible), "invalid predicate bitmap fields")
    json("mode").str match {
      case "scan" =>
        require(fields.isEmpty, "scan plan must not request bitmap storage")
        None
      case "bitmap" =>
        require(json("filter").str == s"candidates_${f.module}" &&
          json("residual").str == s"${f.module}_residual", "predicate symbol mismatch")
        val queries = integer(json("query_count"))
        require(queries >= 0 && queries <= 4096, "invalid predicate query count")
        require(json("discharged").arr.nonEmpty, "bitmap plan has no discharged factor")
        Some(StoragePredicatePlan(fields, queries))
      case other => throw new IllegalArgumentException(s"unsupported predicate mode: $other")
    }
  }
}
