// SPDX-License-Identifier: MulanPSL-2.0
package chisel3

import chisel3.internal.LitBinding
import IntentionModel._

/** Translate Chisel literals into field-level reset assignments.
  * Chisel 6.7 bindings distinguish omitted aggregate members from hardware;
  * entry packing belongs to the executable backend, not this adapter.
  */
object IntentionLiteral {
  def initial(values: Seq[Data], layout: EntryLayout): InitialState = {
    val fields = values.map { value =>
      require(value.topBindingOpt.exists(_.isInstanceOf[LitBinding]),
        "ModelStorage initialization requires a scalar or aggregate literal")
      layout.fields.flatMap { leaf =>
        val member = leaf.path.foldLeft(value) {
          case (record: Record, BundleField(name)) => record.elements(name)
          case (vector: Vec[_], VecElement(index)) => vector(index)
          case _ => throw new IllegalArgumentException("initializer shape differs from storage entry")
        }
        member.litOption.map(literal =>
          FieldInitialValue(leaf.path, literal & IntentionLayout.mask(leaf.width)))
      }
    }.toVector
    FieldInitialState(fields)
  }
}
