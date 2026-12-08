// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import chisel3._
import chisel3.util.HasBlackBoxInline
import scala.collection.immutable.ListMap

private[IntentionModel] final case class IntentionResultField(width: Int, offset: Int) {
  def end: Int = offset + width
}

private[IntentionModel] class IntentionFunctionQueryIO(
  parameters: Vector[Int], bridge: IntentionBridge, exposeOverflow: Boolean
) extends Record {
  val elements = ListMap((Seq("epoch" -> Input(Bool()), "active" -> Input(Bool())) ++
    parameters.zipWithIndex.map { case (w, i) => s"parameter_$i" -> Input(UInt(w.W)) } ++
    (0 until bridge.words).map(i => s"word_$i" -> Output(UInt(64.W))) ++
    (if (exposeOverflow) Seq("overflow" -> Output(Bool())) else Seq.empty)): _*)
  def overflow: Bool = elements("overflow").asInstanceOf[Bool]
  def epoch: Bool = elements("epoch").asInstanceOf[Bool]
  def active: Bool = elements("active").asInstanceOf[Bool]
  def parameter(i: Int): UInt = elements(s"parameter_$i").asInstanceOf[UInt]
  def value(i: Int): UInt = {
    val field = bridge.fields(i)
    val packed = chisel3.util.Cat((0 until bridge.words).reverse.map(j =>
      elements(s"word_$j").asInstanceOf[UInt]))
    packed(field.end - 1, field.offset)
  }
}

/** A combinational query, refreshed by explicit parameters and state publication. */
private[IntentionModel] class IntentionFunctionQueryBridge(
  storage: IntentionId, op: OpId, function: FunctionId, parameters: Vector[Int], results: Vector[Int],
  exposeOverflow: Boolean = false
) extends BlackBox with HasBlackBoxInline {
  require(results.nonEmpty && (parameters ++ results).forall(_ > 0))
  private val bridge = IntentionFunctionCompiler.bridge(ujson.Obj(
    "kind" -> "query", "storage" -> storage.value, "op" -> op.value, "function" -> function.value,
    "parameters" -> ujson.Arr.from(parameters), "results" -> ujson.Arr.from(results),
    "overflow" -> exposeOverflow))
  override def desiredName: String = bridge.name
  val io = IO(new IntentionFunctionQueryIO(parameters, bridge, exposeOverflow))
  setInline(s"$desiredName.sv", bridge.source)
}
