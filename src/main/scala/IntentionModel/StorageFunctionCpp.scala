// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

/** Preserve the packed callback ABI around Verilator's public model interface. */
object StorageFunctionCpp {
  def name(id: FunctionId): String = s"intention_function_${id.value}"
  private[IntentionModel] def prefix(id: FunctionId): String = s"VIntentionFunction_${id.value}"
  private[IntentionModel] def directory(id: FunctionId): String = s"function_${id.value}"
  private def mask(width: Int): String =
    s"UINT64_C(0x${((BigInt(1) << width) - 1).toString(16)})"

  private[IntentionModel] def requireSignature(f: StorageFunctionDef): Unit = {
    require(f.id.value >= 0 && f.inputs.nonEmpty, "invalid function identity or signature")
    require((f.inputs :+ f.output).forall(l => l.totalWidth > 0 && l.totalWidth <= 64),
      "function arguments and result must fit in 64 bits")
  }

  private def function(f: StorageFunctionDef): String = {
    val arguments = f.inputs.indices.map(i => s"std::uint64_t argument_$i").mkString(", ")
    val assignments = f.inputs.zipWithIndex.map { case (layout, i) =>
      s"""  const auto input_$i = argument_$i & ${mask(layout.totalWidth)};
         |  changed |= model.argument_$i != input_$i;
         |  model.argument_$i = input_$i;""".stripMargin
    }.mkString("\n")
    s"""static inline std::uint64_t ${name(f.id)}($arguments) {
       |  intention_function_detail::RestoreContext restore;
       |  auto& state = intention_function_detail::state<${prefix(f.id)}>();
       |  auto& model = state.model;
       |  bool changed = !state.initialized;
       |$assignments
       |  if (changed) { model.eval(); state.initialized = true; }
       |  return model.result & ${mask(f.output.totalWidth)};
       |}""".stripMargin
  }

  private[IntentionModel] def header(functions: Vector[StorageFunctionDef]): String = {
    require(functions.map(_.id).distinct.size == functions.size, "duplicate function ID")
    functions.foreach(requireSignature)
    val ordered = functions.sortBy(_.id.value)
    val includes = ordered.map(f =>
      s"#include \"storage_functions/${directory(f.id)}/${prefix(f.id)}.h\"").mkString("\n")
    s"""// Generated pure combinational functions. Do not edit.
       |#pragma once
       |#include <cstdint>
       |$includes
       |namespace intention_function_detail {
       |struct RestoreContext {
       |  VerilatedContext* previous = Verilated::threadContextp();
       |  ~RestoreContext() { Verilated::threadContextp(previous); }
       |};
       |template<class Model> struct State {
       |  VerilatedContext context;
       |  Model model{&context};
       |  bool initialized = false;
       |};
       |template<class Model> static inline State<Model>& state() {
       |  static thread_local State<Model> state;
       |  return state;
       |}
       |}
       |${ordered.map(function).mkString("\n")}
       |""".stripMargin
  }
}
