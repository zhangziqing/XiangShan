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

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{GatedValidRegNext, XSPerfHistogram}
import utils.QueueModel.{IntentionCallback, Storage}
import xiangshan.mem.prefetch.{BloomQueryBundle, BloomRespBundle}

/** DCache-local implementation of xiangshan.mem.prefetch.BloomFilter.
  * Membership is packed into 64-bit words. Same-word set/clear operations are
  * combined before the write, with clear retaining its original priority.
  */
class DCacheBloomFilter(n: Int, bypass: Boolean = true)(implicit p: Parameters)
  extends DCacheModule with IntentionCallback {
  require(n > 0)

  val io = IO(new DCacheBundle {
    val set = Flipped(ValidIO(new BloomQueryBundle(n)))
    val clr = Flipped(ValidIO(new BloomQueryBundle(n)))
    val query = Vec(LoadPipelineWidth, Flipped(ValidIO(new BloomQueryBundle(n))))
    val resp = Vec(LoadPipelineWidth, ValidIO(new BloomRespBundle))
  })

  private val bitmapWordBits = 64
  private val wordOffset = log2Ceil(bitmapWordBits)
  private val wordCount = (n + bitmapWordBits - 1) / bitmapWordBits
  private val words = Storage(UInt(bitmapWordBits.W), wordCount,
    Some(Seq.fill(wordCount)(0.U(bitmapWordBits.W))))

  private def wordIndex(address: UInt): UInt = (address >> wordOffset).pad(1)
  private def bitIndex(address: UInt): UInt = address.pad(wordOffset)(wordOffset - 1, 0)

  val setEnabled = io.set.valid && io.set.bits.addr < n.U
  val clrEnabled = io.clr.valid && io.clr.bits.addr < n.U
  val setIndex = wordIndex(io.set.bits.addr)
  val clrIndex = wordIndex(io.clr.bits.addr)
  val sameWord = setIndex === clrIndex
  val setWord = words.read(setIndex)
  val clrWord = words.read(clrIndex)
  val setMask = (1.U(bitmapWordBits.W) << bitIndex(io.set.bits.addr))(bitmapWordBits - 1, 0)
  val clrMask = (1.U(bitmapWordBits.W) << bitIndex(io.clr.bits.addr))(bitmapWordBits - 1, 0)
  val nextSetWord = (setWord | setMask) & ~Mux(clrEnabled && sameWord, clrMask, 0.U(bitmapWordBits.W))
  val nextClrWord = clrWord & ~clrMask

  // At most one full write addresses each word. Unselected bits retain current
  // state even when the two request addresses occupy different bits of a word.
  when(setEnabled) { words.write(setIndex, nextSetWord) }
  when(clrEnabled && (!setEnabled || !sameWord)) { words.write(clrIndex, nextClrWord) }

  for (i <- 0 until LoadPipelineWidth) {
    val address = io.query(i).bits.addr
    val current = words.read(wordIndex(address))(bitIndex(address))
    val next = Mux(clrEnabled && address === io.clr.bits.addr, false.B,
      Mux(setEnabled && address === io.set.bits.addr, true.B, current))
    io.resp(i).valid := GatedValidRegNext(io.query(i).valid)
    io.resp(i).bits.res := RegEnable(if (bypass) next else current, io.query(i).valid)
  }

  // All other words retain their value, so these are exactly the original
  // bitmap's changed bits, counting a shared word only once.
  val setChanges = Mux(setEnabled, PopCount(setWord ^ nextSetWord), 0.U)
  val clrChanges = Mux(clrEnabled && (!setEnabled || !sameWord),
    PopCount(clrWord ^ nextClrWord), 0.U)
  assert((setChanges +& clrChanges) <= 2.U)

  // Maintain the original histogram's current-state population without scanning
  // every word. Reset and membership updates commit on the same clock edge.
  val countWidth = log2Ceil(n + 1)
  val validCount = RegInit(0.U(countWidth.W))
  val increment = setEnabled && (!clrEnabled || io.set.bits.addr =/= io.clr.bits.addr) &&
    !setWord(bitIndex(io.set.bits.addr))
  val decrement = clrEnabled && clrWord(bitIndex(io.clr.bits.addr))
  validCount := (validCount +& increment.asUInt - decrement.asUInt)(countWidth - 1, 0)
  XSPerfHistogram("valid_nums", validCount, true.B, 0, n + 1, 20)
}
