// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

/** Preserve the packed callback ABI around generated, stateless C++ functions. */
object StorageFunctionCpp {
  def name(id: FunctionId): String = s"intention_function_${id.value}"
  private[IntentionModel] def fileName(id: FunctionId): String = s"function_${id.value}.hpp"
  private def mask(width: Int): String =
    s"UINT64_C(0x${((BigInt(1) << width) - 1).toString(16)})"

  private[IntentionModel] def requireSignature(f: StorageFunctionDef): Unit = {
    require(f.id.value >= 0 && f.inputs.nonEmpty, "invalid function identity or signature")
    require(f.module.matches("[A-Za-z_][A-Za-z0-9_]*"), "function module must be a C++ identifier")
    require((f.inputs :+ f.output).forall(l => l.totalWidth > 0 && l.totalWidth <= 64),
      "function arguments and result must fit in 64 bits")
  }

  private def function(f: StorageFunctionDef, suffix: String = ""): String = {
    val arguments = f.inputs.indices.map(i => s"std::uint64_t argument_$i").mkString(", ")
    val inputs = f.inputs.zipWithIndex.map { case (layout, i) =>
      s"argument_$i & ${mask(layout.totalWidth)}"
    }.mkString(", ")
    s"""static inline std::uint64_t ${name(f.id)}$suffix($arguments) {
       |  return ${f.module}$suffix($inputs) & ${mask(f.output.totalWidth)};
       |}""".stripMargin
  }

  private def candidates(f: StorageFunctionDef, plan: StoragePredicatePlan): String = {
    val parameters = f.inputs.tail.indices.map(i => s"[[maybe_unused]] std::uint64_t parameter_$i")
    val arguments = f.inputs.tail.zipWithIndex.map { case (l, i) => s"parameter_$i & ${mask(l.totalWidth)}" }
    val queryInputs = (Vector("0") ++ arguments).mkString(", ")
    val queries = (0 until plan.queryCount).map(i =>
      s"const auto query_$i = std::uint64_t{0} - ${f.module}_query$i($queryInputs);").mkString("\n")
    val wordInputs = (plan.fields.map(bit => s"current.template bitmap<$bit>()[word]") ++
      (0 until plan.queryCount).map(i => s"query_$i")).mkString(", ")
    s"""template<class Model>
       |static inline typename Model::Mask intention_candidates_${f.id.value}(
       |    [[maybe_unused]] const Model &current${parameters.map(", " + _).mkString}) {
       |  $queries
       |  typename Model::Mask result{};
       |  for (std::size_t word = 0; word < Model::MaskWords; ++word)
       |    result[word] = ${f.module}_filter($wordInputs);
       |  result.back() &= Model::tailMask();
       |  return result;
       |}""".stripMargin
  }

  private[IntentionModel] def header(functions: Vector[StorageFunctionDef],
    plans: Map[FunctionId, StoragePredicatePlan] = Map.empty): String = {
    require(functions.map(_.id).distinct.size == functions.size, "duplicate function ID")
    require(functions.map(_.module).distinct.size == functions.size, "duplicate function module")
    functions.foreach(requireSignature)
    val ordered = functions.sortBy(_.id.value)
    val includes = ordered.map(f =>
      s"#include \"storage_functions/${fileName(f.id)}\"").mkString("\n")
    s"""// Generated pure combinational functions. Do not edit.
       |#pragma once
       |#include <cstdint>
       |#include <cstddef>
       |$includes
       |${ordered.map(f => function(f) + plans.get(f.id).map(p =>
         "\n" + function(f, "_residual") + "\n" + candidates(f, p)).getOrElse("")).mkString("\n")}
       |""".stripMargin
  }
}
