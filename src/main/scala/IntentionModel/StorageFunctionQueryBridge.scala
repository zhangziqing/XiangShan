// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3._
import chisel3.util.HasBlackBoxInline
import scala.collection.immutable.ListMap

private[IntentionModel] final case class StorageQueryField(width: Int, offset: Int) {
  def end: Int = offset + width
  def word: Int = offset / 64
  def shift: Int = offset % 64
}

private[IntentionModel] class StorageFunctionQueryIO(
  parameters: Vector[Int], abi: StorageBridgeABI, exposeOverflow: Boolean
) extends Record {
  val elements = ListMap((Seq("epoch" -> Input(Bool()), "active" -> Input(Bool())) ++
    parameters.zipWithIndex.map { case (w, i) => s"parameter_$i" -> Input(UInt(w.W)) } ++
    (0 until abi.words).map(i => s"word_$i" -> Output(UInt(64.W))) ++
    (if (exposeOverflow) Seq("overflow" -> Output(Bool())) else Seq.empty)): _*)
  def overflow: Bool = elements("overflow").asInstanceOf[Bool]
  def epoch: Bool = elements("epoch").asInstanceOf[Bool]
  def active: Bool = elements("active").asInstanceOf[Bool]
  def parameter(i: Int): UInt = elements(s"parameter_$i").asInstanceOf[UInt]
  def value(i: Int): UInt = {
    val field = abi.fields(i)
    val packed = chisel3.util.Cat((0 until abi.words).reverse.map(j =>
      elements(s"word_$j").asInstanceOf[UInt]))
    packed(field.end - 1, field.offset)
  }
}

/** A combinational query, refreshed by explicit parameters and state publication. */
private[IntentionModel] class StorageFunctionQueryBridge(
  storage: StorageId, op: OpId, function: FunctionId, parameters: Vector[Int], results: Vector[Int],
  exposeOverflow: Boolean = false
) extends BlackBox with HasBlackBoxInline {
  require(results.nonEmpty && (parameters ++ results).forall(_ > 0))
  private val abi = StorageFunctionCompiler.bridge(ujson.Obj(
    "kind" -> "query", "storage" -> storage.value, "op" -> op.value, "function" -> function.value,
    "parameters" -> ujson.Arr.from(parameters), "results" -> ujson.Arr.from(results),
    "overflow" -> exposeOverflow))
  override def desiredName: String = abi.name
  val io = IO(new StorageFunctionQueryIO(parameters, abi, exposeOverflow))
  setInline(s"$desiredName.sv", abi.source)
}
