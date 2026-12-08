// SPDX-License-Identifier: MulanPSL-2.0
package utils.QueueModel

import chisel3._
import chisel3.Data._
import chisel3.util.{Mux1H, PopCount, log2Ceil}
import scala.language.experimental.macros
import scala.util.DynamicVariable

/** Physical-entry access contract, independent of queue membership. */
abstract class Storage[T <: Data](val entries: Int) {
  def read(index: Int): T
  def read(index: UInt): T

  /** Reads one validated static member path with the same index rules as read. */
  def readField[D <: Data](index: Int, field: FieldOf[T, D]): D
  def readField[D <: Data](index: UInt, field: FieldOf[T, D]): D

  def write(index: UInt, content: T): Unit
  /** Writes one validated static member path of the addressed entry. */
  def writeField[D <: Data](index: UInt, field: FieldOf[T, D], content: D): Unit

  /** Returns one current-state match bit per physical slot, without a hit bound.
    * A disabled query returns zeros; writes are not forwarded.
    */
  def camHitVec[A](f: (T, A) => Bool, arg: A, enabled: Bool = true.B): Seq[Bool]

  /** True when enabled and any current entry matches; disabled queries return false. */
  def camAny[A](f: (T, A) => Bool, arg: A, enabled: Bool = true.B): Bool

  /** Returns `entries` ascending matching indices, padded with the invalid index
    * `entries`. Each unsigned index has width `max(1, log2Ceil(entries + 1))`.
    * Like camHitVec, this is a combinational query of current state.
    */
  def camHitIdx[A](f: (T, A) => Bool, arg: A): Seq[UInt]

  /** Returns `maxHits` (data, hit) pairs in physical index order, padding misses
    * with (zero, false). Asserts if more than `maxHits` entries match.
    */
  def camRead[A](f: (T, A) => Bool, arg: A, maxHits: Int = 1): Seq[(T, Bool)]
  def camWrite[P](f: (T, P) => Bool, param: P, content: T): Unit
  def camWrite[P, D <: Data](
    f: (T, P) => Bool,
    param: P,
    field: FieldOf[T, D],
    content: D
  ): Unit

  final def update(f: T => T): Unit = macro xiangshan.macros.IntentionMacros.update[T]

  /** Backend dispatch keeps the original RTL callback and lazily closes model functions. */
  def updateCaptured(f: T => T, captured: => IntentionFunctionCapture[T, T]): Unit

  /** Transforms only the selected field from its read-only current value.
    * The D => D contract fixes the read/write range in the frontend.
    * Other fields retain earlier same-cycle writes; later overlapping writes win.
    * Assignment normalizes the result to the field type, as with writeField.
    */
  final def updateField[D <: Data](field: FieldOf[T, D], f: D => D): Unit =
    macro xiangshan.macros.IntentionMacros.updateField[T, D]

  def updateFieldCaptured[D <: Data](
    field: FieldOf[T, D], f: D => D, captured: => IntentionFunctionCapture[D, D]
  ): Unit

  /** Maps each read-only current entry to one result in physical index order.
    * The result has `entries` elements; pending writes are not forwarded.
    */
  final def foreach[A <: Data](f: T => A): Seq[A] = macro xiangshan.macros.IntentionMacros.foreach[T, A]

  def foreachCaptured[A <: Data](f: T => A, captured: => IntentionFunctionCapture[T, A]): Seq[A]

  /** Maps only the selected read-only field, fixing the input range in the frontend.
    * Returns one result per physical entry in index order, without write forwarding.
    */
  final def foreachField[D <: Data, A <: Data](field: FieldOf[T, D], f: D => A): Seq[A] =
    macro xiangshan.macros.IntentionMacros.foreachField[T, D, A]

  def foreachFieldCaptured[D <: Data, A <: Data](
    field: FieldOf[T, D], f: D => A, captured: => IntentionFunctionCapture[D, A]
  ): Seq[A]
}

/** Module-body completion callbacks for intention capture, preserving reset inference. */
trait IntentionCallback { this: Module =>
  final def registerIntentionCallback(finish: () => Unit): Unit =
    atModuleBodyEnd { finish() }
}

/** One source-level declaration; the generation scope selects its implementation. */
object Storage {
  trait Backend {
    def apply[T <: Data](gen: T, entries: Int, initial: Option[Seq[T]]): Storage[T]
  }
  object RTL extends Backend {
    def apply[T <: Data](gen: T, entries: Int, initial: Option[Seq[T]]): Storage[T] =
      new RegStorage(gen, entries, initial)
  }
  private val backend = new DynamicVariable[Backend](RTL)

  /** The scope covers the entire elaboration, including nested modules. It is
    * restored on both success and failure; no process-wide backend is retained.
    */
  def withBackend[A](implementation: Backend)(generate: => A): A =
    backend.withValue(implementation)(generate)

  def apply[T <: Data](gen: T, entries: Int, initial: Option[Seq[T]] = None): Storage[T] =
    backend.value(gen, entries, initial)
}

/** Register-backed implementation of the Storage contract. */
class RegStorage[T <: Data](
  gen: T,
  entries: Int,
  initContents: Option[Seq[T]] = None
) extends Storage[T](entries) {
  require(entries > 0, "Storage capacity must be positive")

  private val contents: Vec[T] = initContents match {
    case Some(initial) =>
      require(initial.length == entries, "initial contents must describe every storage entry")
      // The explicit type preserves entry widths; keep aggregate initializers
      // structured so omitted literal fields remain unreset.
      RegInit(Vec(entries, gen), VecInit(initial))
    case None => Reg(Vec(entries, gen))
  }

  override final def read(index: Int): T = {
    require(index >= 0 && index < entries, "static storage index is out of range")
    contents(index).readOnly
  }

  override final def read(index: UInt): T = {
    val selected = (0 until entries).map(slot => index === slot.U)
    val anySelected = selected.reduce(_ || _)
    Mux(anySelected, Mux1H(selected, contents.toSeq), 0.U.asTypeOf(gen)).readOnly
  }

  override final def write(index: UInt, content: T): Unit =
    for (slot <- 0 until entries) {
      when(index === slot.U) { contents(slot) := content }
    }

  override final def readField[D <: Data](index: Int, field: FieldOf[T, D]): D =
    field.select(read(index)).readOnly

  override final def readField[D <: Data](index: UInt, field: FieldOf[T, D]): D = {
    val selected = (0 until entries).map(slot => index === slot.U)
    val values = contents.toSeq.map(entry => field.select(entry))
    Mux(selected.reduce(_ || _), Mux1H(selected, values),
      0.U.asTypeOf(field.select(gen.cloneType))).readOnly
  }

  override final def writeField[D <: Data](
    index: UInt,
    field: FieldOf[T, D],
    content: D
  ): Unit =
    for (slot <- 0 until entries) {
      when(index === slot.U) { field.select(contents(slot)) := content }
    }

  override final def camHitVec[A](f: (T, A) => Bool, arg: A, enabled: Bool): Seq[Bool] =
    contents.toSeq.map(entry => (enabled && f(entry.readOnly, arg)).readOnly)

  override final def camAny[A](f: (T, A) => Bool, arg: A, enabled: Bool): Bool =
    (enabled && camHitVec(f, arg).reduce(_ || _)).readOnly

  private def rankedHitMasks(hits: Seq[Bool], count: Int): Seq[Seq[Bool]] = {
    if (count == 1) Seq(hits)
    else {
      val ranks = hits.indices.map(index => PopCount(hits.take(index)))
      (0 until count).map { rank =>
        hits.indices.map(index => hits(index) && ranks(index) === rank.U)
      }
    }
  }

  override final def camHitIdx[A](f: (T, A) => Bool, arg: A): Seq[UInt] = {
    val indexWidth = math.max(1, log2Ceil(entries + 1))
    val indices = (0 until entries).map(_.U(indexWidth.W))
    rankedHitMasks(camHitVec(f, arg), entries).map { mask =>
      val anyHit = mask.reduce(_ || _)
      Mux(anyHit, Mux1H(mask, indices), entries.U(indexWidth.W)).readOnly
    }
  }

  override final def camRead[A](
    f: (T, A) => Bool,
    arg: A,
    maxHits: Int
  ): Seq[(T, Bool)] = {
    require(maxHits > 0 && maxHits <= entries, "camRead maxHits must be between 1 and entries")
    val values = contents.toSeq.map(_.readOnly)
    val hits = camHitVec(f, arg)
    assert(PopCount(hits) <= maxHits.U, "camRead hit count exceeds maxHits")

    rankedHitMasks(hits, maxHits).map { mask =>
      val anyHit = mask.reduce(_ || _)
      (Mux(anyHit, Mux1H(mask, values), 0.U.asTypeOf(gen)).readOnly, anyHit.readOnly)
    }
  }

  override final def camWrite[P](
    f: (T, P) => Bool,
    param: P,
    content: T
  ): Unit =
    for (slot <- 0 until entries) {
      when(f(contents(slot).readOnly, param)) { contents(slot) := content }
    }

  override final def camWrite[P, D <: Data](
    f: (T, P) => Bool,
    param: P,
    field: FieldOf[T, D],
    content: D
  ): Unit =
    for (slot <- 0 until entries) {
      when(f(contents(slot).readOnly, param)) { field.select(contents(slot)) := content }
    }

  override final def updateCaptured(f: T => T, captured: => IntentionFunctionCapture[T, T]): Unit =
    contents.foreach(entry => entry := f(entry.readOnly))

  override final def updateFieldCaptured[D <: Data](
    field: FieldOf[T, D], f: D => D, captured: => IntentionFunctionCapture[D, D]
  ): Unit =
    contents.foreach { entry =>
      val member = field.select(entry)
      member := f(member.readOnly)
    }

  override final def foreachCaptured[A <: Data](f: T => A, captured: => IntentionFunctionCapture[T, A]): Seq[A] =
    contents.toSeq.map(entry => f(entry.readOnly))

  override final def foreachFieldCaptured[D <: Data, A <: Data](
    field: FieldOf[T, D], f: D => A, captured: => IntentionFunctionCapture[D, A]
  ): Seq[A] =
    contents.toSeq.map(entry => f(field.select(entry).readOnly))
}
