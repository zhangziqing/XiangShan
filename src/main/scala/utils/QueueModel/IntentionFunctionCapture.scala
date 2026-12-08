// SPDX-License-Identifier: MulanPSL-2.0
package utils.QueueModel

import chisel3.Data
import scala.language.experimental.macros

/** Hardware dependencies are sampled by the caller and rebound to function ports.
  * Automatic capture accepts literal lambdas, same-source stable lambda values,
  * and opaque functions that depend only on their explicit argument. Pass an
  * explicit inputs/body capture through the Captured APIs for opaque closures
  * with hardware dependencies that cannot be recovered at the call site.
  */
final case class IntentionFunctionCapture[T <: Data, R <: Data](
  inputs: Vector[Data], body: (T, Vector[Data]) => R
)

object IntentionFunctionCapture {
  def apply[T <: Data, R <: Data](f: T => R): IntentionFunctionCapture[T, R] =
    macro xiangshan.macros.IntentionMacros.capture[T, R]

  /** Flatten Scala sequences without building hardware or changing element order. */
  def grouped[T <: Data, R <: Data](
    groups: Vector[Vector[Data]], callback: (T, Vector[Vector[Data]]) => R
  ): IntentionFunctionCapture[T, R] = {
    val offsets = groups.scanLeft(0)((offset, group) => Math.addExact(offset, group.size))
    IntentionFunctionCapture(groups.flatten, (entry, params) => {
      require(params.size == offsets.last, "Storage capture parameter count mismatch")
      callback(entry, groups.indices.map(i => params.slice(offsets(i), offsets(i + 1))).toVector)
    })
  }
}
