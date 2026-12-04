// SPDX-License-Identifier: MulanPSL-2.0
package xiangshan.mem

import chisel3._
import chisel3.util.log2Up
import org.chipsalliance.cde.config.Parameters
import xiangshan.XSBundle
import xiangshan.backend.Bundles.DynInst
import xiangshan.backend.rob.RobPtr
import xiangshan.cache.HasDCacheParameters
import xiangshan.cache.mmu.HasTlbConst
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

/** Enqueue installs these flags together; wakeup, scheduling and release update fields. */
class LoadQueueReplayStatus extends Bundle {
  val allocated = Bool()
  val scheduled = Bool()
  val blocking = Bool()
  val strict = Bool()
}

/** One physical replay slot; the delayed virtual-address memory stays separate.
  * Uop/vector contents and the blocking SQ pointer have no reset assignments.
  */
class LoadQueueReplayEntry(implicit p: Parameters) extends XSBundle
  with HasDCacheParameters with HasTlbConst {
  val info = new LoadQueueReplayInfo
  val status = new LoadQueueReplayStatus
  val blockSqIdx = new SqPtr
  val missMSHRId = UInt(log2Up(cfg.nMissEntries + 1).W)
  val tlbHintId = UInt(log2Up(loadfiltersize + 1).W)
}

/** Read-only scheduling results; no replay payload leaves the bulk query. */
class LoadQueueReplaySelection extends Bundle {
  val allocated = Bool()
  val highPriority = Bool()
  val lowPriority = Bool()
  val hintSelected = Bool()
  val oldestMatch = Bool()
  val olderMatch = Bool()
}

/** The existing topdown reduction consumes only these ordering keys. */
class LoadQueueReplayDebugMatch(implicit p: Parameters) extends XSBundle {
  val matched = Bool()
  val robIdx = new RobPtr
  val lqIdx = new LqPtr
}
