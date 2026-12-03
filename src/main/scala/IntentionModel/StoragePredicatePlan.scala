// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

/** Compiler-derived facts, regenerated from CHIRRTL and the packed Entry layout.
  * Fields are sorted physical bit offsets; queryCount names the generated query
  * helpers whose one-bit results are broadcast once per query before word scans.
  * These facts are execution metadata rather than additional RTL state.
  */
private[IntentionModel] final case class StoragePredicatePlan(fields: Vector[Int], queryCount: Int)
private[IntentionModel] final case class StorageCompiledFunction(
  definition: StorageFunctionDef, source: String,
  plan: Option[StoragePredicatePlan] = None, planJson: Option[String] = None
)

private[IntentionModel] object StoragePredicatePlan {
  private def integer(value: ujson.Value): Int = {
    require(value.num.isValidInt, "predicate metadata requires an integer")
    value.num.toInt
  }

  def decode(f: StorageFunctionDef, text: String): Option[StoragePredicatePlan] = {
    val json = ujson.read(text)
    require(integer(json("version")) == 1, "unsupported predicate plan version")
    require(json("module").str == f.module, "predicate module mismatch")
    require(integer(json("entry_input")) == 0, "predicate Entry argument mismatch")
    require(json("input_widths").arr.map(integer).toVector == f.inputs.map(_.totalWidth),
      "predicate input widths mismatch")
    val fields = json("fields").arr.map(integer).toVector
    val eligible = f.inputs.head.leaves.filter(_.width == 1).map(_.offset).toSet
    require(fields == fields.distinct.sorted && fields.forall(eligible), "invalid predicate bitmap fields")
    json("mode").str match {
      case "scan" =>
        require(fields.isEmpty, "scan plan must not request bitmap storage")
        None
      case "bitmap" =>
        require(json("filter").str == s"${f.module}_filter" &&
          json("residual").str == s"${f.module}_residual", "predicate symbol mismatch")
        val queries = integer(json("query_count"))
        require(queries >= 0 && queries <= 4096, "invalid predicate query count")
        require(json("discharged").arr.nonEmpty, "bitmap plan has no discharged factor")
        Some(StoragePredicatePlan(fields, queries))
      case other => throw new IllegalArgumentException(s"unsupported predicate mode: $other")
    }
  }

  def usedBits(ir: StorageIR, functions: Map[FunctionId, StorageCompiledFunction]): Vector[Int] = {
    val predicates = ir.operations.collect {
      case q: CamQueryOp => q.predicate
      case w: CamWriteOp => w.predicate
    }.distinct
    predicates.flatMap { id =>
      val f = functions(id)
      require(f.definition.inputs.head == ir.entry, "predicate layout mismatch")
      f.plan.toVector.flatMap(_.fields)
    }.distinct.sorted
  }
}
