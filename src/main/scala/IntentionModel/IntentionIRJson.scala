// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import upickle.default.{ReadWriter, macroRW, read, write}

/** Versioned JSON; BigInt fields use decimal strings, without Double rounding. */
object IntentionIRJson {
  implicit val bigIntRW: ReadWriter[BigInt] = upickle.default.readwriter[String].bimap(_.toString, BigInt(_))
  implicit val intentionIdRW: ReadWriter[IntentionId] = macroRW
  implicit val opIdRW: ReadWriter[OpId] = macroRW
  implicit val valueIdRW: ReadWriter[ValueId] = macroRW
  implicit val sourceRW: ReadWriter[SourceLoc] = macroRW
  implicit val uintRW: ReadWriter[UIntType] = macroRW
  implicit val sintRW: ReadWriter[SIntType] = macroRW
  implicit lazy val bundleRW: ReadWriter[BundleType] = macroRW
  implicit lazy val vecRW: ReadWriter[VecType] = macroRW
  implicit lazy val typeRW: ReadWriter[IntentionType] = ReadWriter.merge(uintRW, sintRW, bundleRW, vecRW)
  implicit val fieldRW: ReadWriter[BundleField] = macroRW
  implicit val elementRW: ReadWriter[VecElement] = macroRW
  implicit val stepRW: ReadWriter[FieldStep] = ReadWriter.merge(fieldRW, elementRW)
  // Preserve the existing leaf encoding for typed in-memory fields.
  implicit val entryFieldRW: ReadWriter[EntryField] =
    upickle.default.readwriter[ujson.Value].bimap[EntryField](
      field => ujson.Obj(
        "path" -> upickle.default.writeJs(field.path), "offset" -> field.offset,
        "width" -> field.width, "signed" -> field.signed),
      json => {
        val width = read[Int](json("width"))
        val tpe = if (read[Boolean](json("signed"))) SIntType(width) else UIntType(width)
        EntryField(read[Vector[FieldStep]](json("path")), tpe, read[Int](json("offset")), width)
      })
  implicit val layoutRW: ReadWriter[EntryLayout] = macroRW
  implicit val signalRW: ReadWriter[SignalRef] = macroRW
  implicit val signalValueRW: ReadWriter[SignalValue] = macroRW
  implicit val constantRW: ReadWriter[ConstantValue] = macroRW
  implicit val readResultRW: ReadWriter[ReadResultValue] = macroRW
  implicit val bindingRW: ReadWriter[ValueBinding] = ReadWriter.merge(signalValueRW, constantRW, readResultRW)
  implicit val valueRW: ReadWriter[IntentionValue] = macroRW
  implicit val operandRW: ReadWriter[Operand] = macroRW
  implicit val resetRW: ReadWriter[ResetSpec] = macroRW
  implicit val unspecifiedRW: ReadWriter[UnspecifiedInitialState.type] = macroRW
  implicit val fieldInitialValueRW: ReadWriter[FieldInitialValue] = macroRW
  implicit val fieldInitialRW: ReadWriter[FieldInitialState] = macroRW
  implicit val initialRW: ReadWriter[InitialState] = ReadWriter.merge(unspecifiedRW, fieldInitialRW)
  implicit val anyMatchRW: ReadWriter[AnyMatch.type] = macroRW
  implicit val hitVecRW: ReadWriter[HitVector.type] = macroRW
  implicit val hitIdxRW: ReadWriter[HitIndices.type] = macroRW
  implicit val matchesRW: ReadWriter[ReadMatches] = macroRW
  implicit val queryRW: ReadWriter[CamQuery] = ReadWriter.merge(anyMatchRW, hitVecRW, hitIdxRW, matchesRW)
  implicit val readRW: ReadWriter[ReadOp] = macroRW
  implicit val readFieldRW: ReadWriter[ReadFieldOp] = macroRW
  implicit val writeRW: ReadWriter[WriteOp] = macroRW
  implicit val writeFieldRW: ReadWriter[WriteFieldOp] = macroRW
  implicit val functionIdRW: ReadWriter[FunctionId] = macroRW
  implicit val camQueryRW: ReadWriter[CamQueryOp] = macroRW
  implicit val camWriteRW: ReadWriter[CamWriteOp] = macroRW
  implicit val updateRW: ReadWriter[UpdateOp] = macroRW
  implicit val foreachRW: ReadWriter[ForeachOp] = macroRW
  implicit val updateFieldRW: ReadWriter[UpdateFieldOp] = macroRW
  implicit val foreachFieldRW: ReadWriter[ForeachFieldOp] = macroRW
  implicit val opRW: ReadWriter[IntentionOperation] =
    ReadWriter.merge(readRW, readFieldRW, writeRW, writeFieldRW, camQueryRW, camWriteRW,
      updateRW, foreachRW, updateFieldRW, foreachFieldRW)
  implicit val functionRW: ReadWriter[IntentionFunction] = macroRW
  implicit val irRW: ReadWriter[IntentionIR] = macroRW

  def encode(ir: IntentionIR): String = write(ir, indent = 2)
  private[IntentionModel] def readId(json: String): IntentionId = read[IntentionId](ujson.read(json)("id"))
  def decode(json: String): IntentionIR = {
    val ir = read[IntentionIR](json)
    IntentionIR.validate(ir)
    ir
  }

}
