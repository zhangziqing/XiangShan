// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

/** Preserve the packed callback ABI around generated, stateless C++ functions. */
object StorageFunctionCpp {
  def name(id: FunctionId): String = s"intention_function_${id.value}"
  private[IntentionModel] def fileName(id: FunctionId): String = s"function_${id.value}.hpp"
  private[IntentionModel] def callable(f: StorageCompiledFunction): String =
    name(f.definition.id) + "_columns{}"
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

  private[IntentionModel] def header(functions: Vector[StorageFunctionDef],
    predicates: Set[FunctionId] = Set.empty): String = {
    require(functions.map(_.id).distinct.size == functions.size, "duplicate function ID")
    require(functions.map(_.module).distinct.size == functions.size, "duplicate function module")
    functions.foreach(requireSignature)
    val ordered = functions.sortBy(_.id.value)
    val includes = ordered.map(f =>
      s"#include \"storage_functions/${fileName(f.id)}\"").mkString("\n")
    val wrappers = ordered.map { f =>
      val generated = (if (predicates(f.id)) "predicate_" else "columns_") + f.module
      function(f) + s"\nusing ${name(f.id)}_columns = $generated;"
    }.mkString("\n")
    s"""// Generated pure combinational functions. Do not edit.
       |#pragma once
       |#include <cstdint>
       |#include <cstddef>
       |$includes
       |$wrappers
       |""".stripMargin
  }
}
