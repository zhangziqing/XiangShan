/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.cache

import freechips.rocketchip.tilelink.ClientMetadata
import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import chisel3.experimental.BundleLiterals._
import xiangshan.{L1CacheErrorInfo}
import utils.QueueModel.{FieldOf, IntentionCallback, Storage}
import xiangshan.cache.CacheInstrucion._

class Meta(implicit p: Parameters) extends DCacheBundle {
  val coh = new ClientMetadata
}

object Meta {
  def apply(meta: UInt)(implicit p: Parameters) = {
    val m = Wire(new Meta)
    m.coh := meta.asTypeOf(new ClientMetadata)
    m
  }
}

class TLError(implicit p: Parameters) extends DCacheBundle {
  val tl_denied = Bool()
  val tl_corrupt = Bool()
}

class MetaReadReq(implicit p: Parameters) extends DCacheBundle {
  val idx = UInt(idxBits.W)
  val way_en = UInt(nWays.W)
}

class CohMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val meta = new Meta
}

class FlagMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val flag = Bool()
}

class ErrorMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val error = new TLError()
}

// Ways share the set index and reset; masks still update each way independently.
class CohMetaEntry(implicit p: Parameters) extends DCacheBundle {
  val ways = Vec(nWays, new Meta)
}

class L1CohMetaArray(readPorts: Int, writePorts: Int, bypassRead: Boolean = true)(implicit p: Parameters) extends DCacheModule with IntentionCallback {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, new Meta)))
    val write = Vec(writePorts, Flipped(DecoupledIO(new CohMetaWriteReq)))
  })

  // A set is one physical entry: every read selects all ways together.
  private val entries = Storage(new CohMetaEntry, nSets,
    Some(Seq.fill(nSets)((new CohMetaEntry).Lit(
      (0 until nWays).map(way => ((entry: CohMetaEntry) => entry.ways(way).coh.state -> 0.U)): _*))))
  private val wayFields = (0 until nWays).map(way => FieldOf(new CohMetaEntry)(_.ways(way)))

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s0_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s0_way_wdata = Wire(Vec(nWays, Vec(writePorts, new Meta)))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, new Meta)))

  (io.read.zip(io.resp)).zipWithIndex.foreach {
    case ((read, resp), i) =>
      read.ready := true.B
      val readIndex = if (bypassRead) read.bits.idx else RegEnable(read.bits.idx, read.valid)
      val readEntry = entries.read(readIndex)
      (0 until nWays).map(way => {
        val read_way_bypass = WireInit(false.B)
        val bypass_data = Wire(new Meta)
        bypass_data := DontCare
        (0 until writePorts).map { wport =>
          when(s1_way_wen(way)(wport) && s1_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s1_way_wdata(way)(wport)
          }
          when(s0_way_wen(way)(wport) && s0_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s0_way_wdata(way)(wport)
          }
        }
        if (bypassRead) {
          resp(way) := Mux(
            RegEnable(read_way_bypass, read.valid),
            RegEnable(bypass_data, read_way_bypass),
            RegEnable(readEntry.ways(way), read.valid)
          )
        } else {
          resp(way) := readEntry.ways(way)
        }
      })
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s0_way_waddr(way)(wport) := write.bits.idx
          s0_way_wdata(way)(wport) := write.bits.meta
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(s0_way_waddr(way)(wport), s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(s0_way_wdata(way)(wport), s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            entries.writeField(s1_way_waddr(way)(wport), wayFields(way), s1_way_wdata(way)(wport))
          }
      }
  }
}

// Ways share the set index and reset; masks still update each way independently.
class FlagMetaEntry(implicit p: Parameters) extends DCacheBundle {
  val ways = Vec(nWays, Bool())
}

class L1FlagMetaArray(readPorts: Int, writePorts: Int, enableBypass: Boolean = false)(implicit p: Parameters) extends DCacheModule with IntentionCallback {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, Bool())))
    val write = Vec(writePorts, Flipped(DecoupledIO(new FlagMetaWriteReq)))
    // customized cache op port
    // val cacheOp = Flipped(new L1CacheInnerOpIO)
  })

  // A set is one physical entry: every read selects all ways together.
  private val entries = Storage(new FlagMetaEntry, nSets,
    Some(Seq.fill(nSets)((new FlagMetaEntry).Lit(
      (0 until nWays).map(way => ((entry: FlagMetaEntry) => entry.ways(way) -> false.B)): _*))))
  private val wayFields = (0 until nWays).map(way => FieldOf(new FlagMetaEntry)(_.ways(way)))

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s0_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s0_way_wdata = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, Bool())))

  (io.read.zip(io.resp)).zipWithIndex.foreach {
    case ((read, resp), i) =>
      read.ready := true.B
      val readEntry = entries.read(RegEnable(read.bits.idx, read.valid))
      (0 until nWays).map(way => {
        val read_way_bypass = WireInit(false.B)
        val bypass_data = Wire(Bool())
        bypass_data := DontCare
        (0 until writePorts).map { wport =>
          when(s1_way_wen(way)(wport) && s1_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s1_way_wdata(way)(wport)
          }
          when(s0_way_wen(way)(wport) && s0_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s0_way_wdata(way)(wport)
          }
        }

        if (enableBypass) {
          resp(way) := Mux(
            RegEnable(read_way_bypass, read.valid),
            RegEnable(bypass_data, read_way_bypass),
            readEntry.ways(way)
          )
        } else {
          resp(way) := readEntry.ways(way)
        }
      })
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s0_way_waddr(way)(wport) := write.bits.idx
          s0_way_wdata(way)(wport) := write.bits.flag
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(s0_way_waddr(way)(wport), s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(s0_way_wdata(way)(wport), s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            entries.writeField(s1_way_waddr(way)(wport), wayFields(way), s1_way_wdata(way)(wport))
          }
      }
  }
}

// Ways share the set index and reset; masks still update each way independently.
class ErrorMetaEntry(implicit p: Parameters) extends DCacheBundle {
  val ways = Vec(nWays, new TLError())
}

class L1ErrorMetaArray(readPorts: Int, writePorts: Int, enableBypass: Boolean = true)(implicit p: Parameters) extends DCacheModule with IntentionCallback {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, new TLError())))
    val write = Vec(writePorts, Flipped(DecoupledIO(new ErrorMetaWriteReq())))
  })

  // A set is one physical entry: every read selects all ways together.
  private val entries = Storage(new ErrorMetaEntry, nSets,
    Some(Seq.fill(nSets)((new ErrorMetaEntry).Lit(
      (0 until nWays).flatMap(way => Seq(
        ((entry: ErrorMetaEntry) => entry.ways(way).tl_denied -> false.B),
        ((entry: ErrorMetaEntry) => entry.ways(way).tl_corrupt -> false.B))): _*))))
  private val wayFields = (0 until nWays).map(way => FieldOf(new ErrorMetaEntry)(_.ways(way)))

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s0_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s0_way_wdata = Wire(Vec(nWays, Vec(writePorts, new TLError())))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, new TLError())))

  (io.read.zip(io.resp)).zipWithIndex.foreach {
    case ((read, resp), i) =>
      read.ready := true.B
      val readEntry = entries.read(RegEnable(read.bits.idx, read.valid))
      (0 until nWays).map(way => {
        val read_way_bypass = WireInit(false.B)
        val bypass_data = Wire(new TLError())
        bypass_data := DontCare
        (0 until writePorts).map { wport =>
          when(s1_way_wen(way)(wport) && s1_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s1_way_wdata(way)(wport)
          }
          when(s0_way_wen(way)(wport) && s0_way_waddr(way)(wport) === read.bits.idx) {
            read_way_bypass := true.B
            bypass_data := s0_way_wdata(way)(wport)
          }
        }

        if (enableBypass) {
          resp(way) := Mux(
            RegEnable(read_way_bypass, read.valid),
            RegEnable(bypass_data, read_way_bypass),
            readEntry.ways(way)
          )
        } else {
          resp(way) := readEntry.ways(way)
        }
      })
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s0_way_waddr(way)(wport) := write.bits.idx
          s0_way_wdata(way)(wport) := write.bits.error
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(s0_way_waddr(way)(wport), s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(s0_way_wdata(way)(wport), s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            entries.writeField(s1_way_waddr(way)(wport), wayFields(way), s1_way_wdata(way)(wport))
          }
      }
  }
}

class SourceMetaWriteReq(implicit p: Parameters) extends MetaReadReq {
  val source = UInt(L1PfSourceBits.W)
}

// Ways share the set index and reset; masks still update each way independently.
class PrefetchSourceEntry(implicit p: Parameters) extends DCacheBundle {
  val ways = Vec(nWays, UInt(L1PfSourceBits.W))
}

class L1PrefetchSourceArray(readPorts: Int, writePorts: Int)(implicit p: Parameters) extends DCacheModule with IntentionCallback {
  val io = IO(new Bundle() {
    val read = Vec(readPorts, Flipped(DecoupledIO(new MetaReadReq)))
    val resp = Output(Vec(readPorts, Vec(nWays, UInt(L1PfSourceBits.W))))
    val write = Vec(writePorts, Flipped(DecoupledIO(new SourceMetaWriteReq)))
  })

  // A set is one physical entry: every read selects all ways together.
  private val entries = Storage(new PrefetchSourceEntry, nSets,
    Some(Seq.fill(nSets)((new PrefetchSourceEntry).Lit(
      (0 until nWays).map(way => ((entry: PrefetchSourceEntry) => entry.ways(way) -> 0.U)): _*))))
  private val wayFields = (0 until nWays).map(way => FieldOf(new PrefetchSourceEntry)(_.ways(way)))

  val s0_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_wen = Wire(Vec(nWays, Vec(writePorts, Bool())))
  val s1_way_waddr = Wire(Vec(nWays, Vec(writePorts, UInt(idxBits.W))))
  val s1_way_wdata = Wire(Vec(nWays, Vec(writePorts, UInt(L1PfSourceBits.W))))

  (io.read.zip(io.resp)).zipWithIndex.foreach {
    case ((read, resp), i) =>
      read.ready := true.B
      val readEntry = entries.read(RegEnable(read.bits.idx, read.valid))
      (0 until nWays).map(way => {
        val read_way_bypass = WireInit(false.B)
        val bypass_data = Wire(UInt(L1PfSourceBits.W))
        bypass_data := DontCare
        (0 until writePorts).map(wport =>
          when(s1_way_wen(way)(wport) && s1_way_waddr(way)(wport) === read.bits.idx){
            read_way_bypass := true.B
            bypass_data := s1_way_wdata(way)(wport)
          }
        )
        resp(way) := Mux(
          RegEnable(read_way_bypass, read.valid),
          RegEnable(bypass_data, read_way_bypass),
          readEntry.ways(way)
        )
      })
  }

  io.write.zipWithIndex.foreach {
    case (write, wport) =>
      write.ready := true.B
      write.bits.way_en.asBools.zipWithIndex.foreach {
        case (wen, way) =>
          s0_way_wen(way)(wport) := write.valid && wen
          s1_way_wen(way)(wport) := RegNext(s0_way_wen(way)(wport))
          s1_way_waddr(way)(wport) := RegEnable(write.bits.idx, s0_way_wen(way)(wport))
          s1_way_wdata(way)(wport) := RegEnable(write.bits.source, s0_way_wen(way)(wport))
          when (s1_way_wen(way)(wport)) {
            entries.writeField(s1_way_waddr(way)(wport), wayFields(way), s1_way_wdata(way)(wport))
          }
      }
  }
}
