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
    validateDecoded(ir)
    ir
  }

  // Serialized descriptors bypass the typed capture API.
  private def validateDecoded(ir: IntentionIR): Unit = {
    require(ir.schemaVersion == 7 || ir.schemaVersion == IntentionIR.CurrentVersion, "unsupported storage IR schema")
    require(ir.id.value >= 0 && ir.entries > 0, "invalid storage identity or capacity")
    require(ir.entry == EntryLayout.get(ir.entry.`type`), "inconsistent entry layout or packing")
    require(ir.clock.target.nonEmpty && ir.clock.tpe == UIntType(1), "invalid clock reference")
    require(ir.reset.signal.target.nonEmpty && ir.reset.signal.tpe == UIntType(1), "invalid reset reference")
    require(ir.instancePath.forall(_.nonEmpty), "empty instance path")
    def bits(value: BigInt, tpe: IntentionType): Unit =
      require(value >= 0 && value <= EntryLayout.mask(EntryLayout.width(tpe)), "constant out of range")
    ir.initial match {
      case FieldInitialState(entries) =>
        require(entries.size == ir.entries, "initial state must describe every entry")
        val leaves = ir.entry.fields.map(leaf => leaf.path -> leaf).toMap
        entries.foreach { fields =>
          require(fields.map(_.path).distinct.size == fields.size, "duplicate reset field")
          fields.foreach { field =>
            val leaf = leaves.getOrElse(field.path,
              throw new IllegalArgumentException("reset assignment must select a scalar entry field"))
            bits(field.value, UIntType(leaf.width))
          }
        }
      case UnspecifiedInitialState => ()
    }
    require(ir.values.map(_.id).distinct.size == ir.values.size, "duplicate value ID")
    require(ir.values.forall(_.id.value >= 0), "negative value ID")
    val values = ir.values.map(v => v.id -> v).toMap
    def tpe(id: ValueId): IntentionType = values.getOrElse(id,
      throw new IllegalArgumentException(s"unresolved value $id")).tpe
    def operand(op: Operand): IntentionType = tpe(op.value)
    def signal(ref: SignalRef, expected: IntentionType): Unit =
      require(ref.target.nonEmpty && (ref.tpe == expected ||
        ref.tpe == UIntType(EntryLayout.width(expected))), "invalid signal binding")
    ir.values.foreach { v =>
      EntryLayout.width(v.tpe)
      v.binding match {
        case ConstantValue(b) => bits(b, v.tpe)
        case SignalValue(s) => signal(s, v.tpe)
        case ReadResultValue(_, s) => signal(s, v.tpe)
      }
    }
    require(ir.functions.map(_.id).distinct.size == ir.functions.size, "duplicate function ID")
    ir.functions.foreach { f =>
      require(f.id.value >= 0 && f.module.nonEmpty && f.body.nonEmpty,
        "invalid function identity or body")
      require(f.inputs.nonEmpty && f.inputClasses.size == f.inputs.size && f.inputClasses.forall(_.nonEmpty) && f.outputClass.nonEmpty,
        "invalid function capture metadata")
      require(f.source.file.nonEmpty && f.source.line > 0 && f.source.column.forall(_ > 0), "invalid function source")
      (f.inputs :+ f.output).foreach(l => require(l == EntryLayout.get(l.`type`), "invalid function layout"))
    }
    val functions = ir.functions.map(f => f.id -> f).toMap
    def function(
      id: FunctionId, params: Vector[Operand], input: IntentionType = ir.entry.`type`
    ): IntentionFunction = {
      val f = functions.getOrElse(id, throw new IllegalArgumentException(s"unresolved function $id"))
      require(f.inputs.map(_.`type`) == Vector(input) ++ params.map(operand), "function signature mismatch")
      f
    }
    require(ir.operations.map(_.id).distinct.size == ir.operations.size, "duplicate operation ID")
    require(ir.operations.map(_.ordinal) == ir.operations.indices.toVector, "non-contiguous operation order")
    val resultOwners = scala.collection.mutable.Map.empty[ValueId, OpId]
    def result(owner: OpId, id: ValueId, expected: IntentionType): Unit = {
      require(tpe(id) == expected && resultOwners.put(id, owner).isEmpty,
        "invalid or multiply defined operation result")
    }
    def guard(g: Operand): Unit = require(operand(g) == UIntType(1), "guard must be one bit")
    def index(i: Operand): Unit = require(operand(i).isInstanceOf[UIntType], "index must be unsigned")
    def field(path: Option[Vector[FieldStep]]): IntentionType = path match {
      case Some(p) => require(p.nonEmpty, "field writes must select a member"); EntryLayout.field(ir.entry, p)._1
      case None => ir.entry.`type`
    }
    ir.operations.foreach { op =>
      require(op.id.value >= 0 && op.source.file.nonEmpty && op.source.line > 0, "invalid operation metadata")
      require(op.source.column.forall(_ > 0), "invalid source column")
      op match {
        case ReadOp(id, _, i, r, _) =>
          index(i); result(id, r, ir.entry.`type`)
          require(values(r).binding match { case ReadResultValue(`id`, _) => true; case _ => false },
            "read result anchor mismatch")
        case ReadFieldOp(id, _, i, p, r, _) =>
          index(i); result(id, r, field(Some(p)))
          require(values(r).binding match { case ReadResultValue(`id`, _) => true; case _ => false },
            "field read result anchor mismatch")
        case WriteOp(_, _, g, i, v, _) => guard(g); index(i); require(operand(v) == ir.entry.`type`)
        case WriteFieldOp(_, _, g, i, p, v, _) => guard(g); index(i); require(operand(v) == field(Some(p)))
        case CamQueryOp(id, _, query, p, params, rs, _, enabled) =>
          enabled.foreach(guard)
          require(enabled.isEmpty || query == AnyMatch || query == HitVector,
            "explicit enable requires a mask or scalar query")
          require(function(p, params).output.`type` == UIntType(1))
          query match {
            case AnyMatch => require(rs.size == 1); result(id, rs.head, UIntType(1))
            case HitVector => require(rs.size == ir.entries); rs.foreach(result(id, _, UIntType(1)))
            case HitIndices =>
              require(rs.size == ir.entries)
              val indexType = UIntType(math.max(1, BigInt(ir.entries).bitLength))
              rs.foreach(result(id, _, indexType))
            case ReadMatches(n) =>
              require(n > 0 && n <= ir.entries && rs.size == n * 2)
              rs.grouped(2).foreach { pair =>
                result(id, pair(0), ir.entry.`type`)
                result(id, pair(1), UIntType(1))
              }
          }
        case CamWriteOp(_, _, g, p, params, path, v, _) =>
          guard(g); require(function(p, params).output.`type` == UIntType(1)); require(operand(v) == field(path))
        case UpdateOp(_, _, g, transform, params, _) =>
          guard(g); require(function(transform, params).output.`type` == ir.entry.`type`)
        case UpdateFieldOp(_, _, g, p, transform, params, _) =>
          guard(g)
          val input = field(Some(p))
          require(function(transform, params, input).output.`type` == input)
        case ForeachFieldOp(id, _, p, transform, params, rs, _) =>
          require(rs.size == ir.entries)
          val output = function(transform, params, field(Some(p))).output.`type`
          rs.foreach(result(id, _, output))
        case ForeachOp(id, _, transform, params, rs, _) =>
          require(rs.size == ir.entries)
          val output = function(transform, params).output.`type`
          rs.foreach(result(id, _, output))
      }
    }
    ir.values.foreach { v => v.binding match {
      case ReadResultValue(op, _) =>
        require(resultOwners.get(v.id).contains(op), "orphaned or mismatched result anchor")
      case _ => ()
    } }
  }
}
