// SPDX-License-Identifier: MulanPSL-2.0
package utils.QueueModel

import chisel3.Data
import scala.language.experimental.macros

/** Hardware dependencies are sampled by the caller and rebound to function ports. */
final case class StorageFunctionCapture[T <: Data, R <: Data](
  inputs: Vector[Data], body: (T, Vector[Data]) => R
)

object StorageFunctionCapture {
  def apply[T <: Data, R <: Data](f: T => R): StorageFunctionCapture[T, R] =
    macro xiangshan.macros.StorageMacros.capture[T, R]

  /** Flatten Scala sequences without building hardware or changing element order. */
  def grouped[T <: Data, R <: Data](
    groups: Vector[Vector[Data]], callback: (T, Vector[Vector[Data]]) => R
  ): StorageFunctionCapture[T, R] = {
    val offsets = groups.scanLeft(0)((offset, group) => Math.addExact(offset, group.size))
    StorageFunctionCapture(groups.flatten, (entry, params) => {
      require(params.size == offsets.last, "Storage capture parameter count mismatch")
      callback(entry, groups.indices.map(i => params.slice(offsets(i), offsets(i + 1))).toVector)
    })
  }
}
