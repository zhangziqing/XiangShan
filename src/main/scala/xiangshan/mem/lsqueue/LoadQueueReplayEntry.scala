// SPDX-License-Identifier: MulanPSL-2.0
package xiangshan.mem

import chisel3._
import org.chipsalliance.cde.config.Parameters
import xiangshan.XSBundle
import xiangshan.backend.Bundles.DynInst
import xiangshan.cache.HasDCacheParameters
import xiangshan.cache.wpu.ReplayCarry

/** Fields installed together on every accepted new or returned enqueue. */
class LoadQueueReplayInfo(implicit p: Parameters) extends XSBundle with HasDCacheParameters {
  val uop = new DynInst
  val vecReplay = new VecReplayInfo
  val debugVaddr = UInt(VAddrBits.W)
  val cause = UInt(LoadReplayCauses.allCauses.W)
  val replacementUpdated = Bool()
  val missDbUpdated = Bool()
  val replayCarry = new ReplayCarry(nWays)
  val dataInLastBeat = Bool()
}

/** One physical replay slot; the delayed virtual-address memory stays separate. */
class LoadQueueReplayEntry(implicit p: Parameters) extends XSBundle {
  val info = new LoadQueueReplayInfo
}
