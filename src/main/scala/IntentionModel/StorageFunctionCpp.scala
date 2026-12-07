// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

/** Bind generated column and predicate callables to Storage function IDs. */
object StorageFunctionCpp {
  def name(id: FunctionId): String = s"intention_function_${id.value}"
  private[IntentionModel] def fileName(id: FunctionId): String = s"function_${id.value}.hpp"
  private[IntentionModel] def callable(f: StorageCompiledFunction): String =
    name(f.definition.id) + "_columns{}"
  private[IntentionModel] def fieldCallable(id: FunctionId, layout: EntryLayout, path: Vector[FieldStep]): String = {
    val (first, count) = StorageLayout.columns(layout, path)
    s"intention::StorageFieldFunction<$first, $count, ${name(id)}_columns>{}"
  }
  private[IntentionModel] def requireSignature(f: StorageFunctionDef): Unit = {
    require(f.id.value >= 0 && f.inputs.nonEmpty, "invalid function identity or signature")
    require(f.module.matches("[A-Za-z_][A-Za-z0-9_]*"), "function module must be a C++ identifier")
    require((f.inputs :+ f.output).forall(l => l.totalWidth > 0 && l.totalWidth <= 64),
      "function arguments and result must fit in 64 bits")
  }

  private[IntentionModel] def header(functions: Vector[StorageFunctionDef],
    predicates: Set[FunctionId] = Set.empty): String = {
    require(functions.map(_.id).distinct.size == functions.size, "duplicate function ID")
    require(functions.map(_.module).distinct.size == functions.size, "duplicate function module")
    functions.foreach(requireSignature)
    val ordered = functions.sortBy(_.id.value)
    val includes = ordered.map(f =>
      s"#include \"storage_functions/${fileName(f.id)}\"").mkString("\n")
    val aliases = ordered.map { f =>
      val generated = (if (predicates(f.id)) "predicate_" else "columns_") + f.module
      s"using ${name(f.id)}_columns = $generated;"
    }.mkString("\n")
    s"""// Generated pure combinational functions. Do not edit.
       |#pragma once
       |$includes
       |$aliases
       |""".stripMargin
  }
}
