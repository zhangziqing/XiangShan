// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import upickle.default.{ReadWriter, macroRW, read, write}

/** Versioned JSON; BigInt fields use decimal strings, without Double rounding. */
object StorageIRJson {
  implicit val bigIntRW: ReadWriter[BigInt] = upickle.default.readwriter[String].bimap(_.toString, BigInt(_))
  implicit val storageIdRW: ReadWriter[StorageId] = macroRW
  implicit val opIdRW: ReadWriter[OpId] = macroRW
  implicit val valueIdRW: ReadWriter[ValueId] = macroRW
  implicit val sourceRW: ReadWriter[SourceLoc] = macroRW
  implicit val uintRW: ReadWriter[UIntType] = macroRW
  implicit val sintRW: ReadWriter[SIntType] = macroRW
  implicit lazy val bundleRW: ReadWriter[BundleType] = macroRW
  implicit lazy val vecRW: ReadWriter[VecType] = macroRW
  implicit lazy val typeRW: ReadWriter[StorageType] = ReadWriter.merge(uintRW, sintRW, bundleRW, vecRW)
  implicit val fieldRW: ReadWriter[BundleField] = macroRW
  implicit val elementRW: ReadWriter[VecElement] = macroRW
  implicit val stepRW: ReadWriter[FieldStep] = ReadWriter.merge(fieldRW, elementRW)
  implicit val leafRW: ReadWriter[LeafLayout] = macroRW
  implicit val layoutRW: ReadWriter[EntryLayout] = macroRW
  implicit val signalRW: ReadWriter[SignalRef] = macroRW
  implicit val signalValueRW: ReadWriter[SignalValue] = macroRW
  implicit val constantRW: ReadWriter[ConstantValue] = macroRW
  implicit val readResultRW: ReadWriter[ReadResultValue] = macroRW
  implicit val bindingRW: ReadWriter[ValueBinding] = ReadWriter.merge(signalValueRW, constantRW, readResultRW)
  implicit val valueRW: ReadWriter[StorageValue] = macroRW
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
  implicit val updateFieldRW: ReadWriter[UpdateFieldOp] = macroRW
  implicit val foreachRW: ReadWriter[ForeachOp] = macroRW
  implicit val foreachFieldRW: ReadWriter[ForeachFieldOp] = macroRW
  implicit val opRW: ReadWriter[StorageOp] =
    ReadWriter.merge(readRW, readFieldRW, writeRW, writeFieldRW, camQueryRW, camWriteRW,
      updateRW, updateFieldRW, foreachRW, foreachFieldRW)
  implicit val functionDefRW: ReadWriter[StorageFunctionDef] = macroRW
  implicit val irRW: ReadWriter[StorageIR] = macroRW

  def encode(ir: StorageIR): String = write(ir, indent = 2)
  private[IntentionModel] def readId(json: String): StorageId = read[StorageId](ujson.read(json)("id"))
  def decode(json: String): StorageIR = {
    val ir = read[StorageIR](json)
    validateDecoded(ir)
    ir
  }

  // Serialized descriptors bypass the typed capture API.
  private def validateDecoded(ir: StorageIR): Unit = {
    require(Set(6, StorageIR.CurrentVersion)(ir.schemaVersion), "unsupported storage IR schema")
    require(ir.schemaVersion == StorageIR.CurrentVersion || !ir.operations.exists {
      case _: ReadFieldOp | _: UpdateFieldOp | _: ForeachFieldOp => true
      case _ => false
    }, "field operations require schema 7")
    require(ir.id.value >= 0 && ir.entries > 0, "invalid storage identity or capacity")
    require(ir.entry == StorageLayout(ir.entry.shape), "inconsistent entry layout or packing")
    require(ir.clock.target.nonEmpty && ir.clock.tpe == UIntType(1), "invalid clock reference")
    require(ir.reset.signal.target.nonEmpty && ir.reset.signal.tpe == UIntType(1), "invalid reset reference")
    require(ir.instancePath.forall(_.nonEmpty), "empty instance path")
    def bits(value: BigInt, tpe: StorageType): Unit =
      require(value >= 0 && value <= StorageLayout.mask(StorageLayout.width(tpe)), "constant out of range")
    ir.initial match {
      case FieldInitialState(entries) =>
        require(entries.size == ir.entries, "initial state must describe every entry")
        val leaves = ir.entry.leaves.map(leaf => leaf.path -> leaf).toMap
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
    def tpe(id: ValueId): StorageType = values.getOrElse(id,
      throw new IllegalArgumentException(s"unresolved value $id")).tpe
    def operand(op: Operand): StorageType = tpe(op.value)
    def signal(ref: SignalRef, expected: StorageType): Unit =
      require(ref.target.nonEmpty && (ref.tpe == expected ||
        ref.tpe == UIntType(StorageLayout.width(expected))), "invalid signal binding")
    ir.values.foreach { v =>
      StorageLayout.width(v.tpe)
      v.binding match {
        case ConstantValue(b) => bits(b, v.tpe)
        case SignalValue(s) => signal(s, v.tpe)
        case ReadResultValue(_, s) => signal(s, v.tpe)
      }
    }
    require(ir.functions.map(_.id).distinct.size == ir.functions.size, "duplicate function ID")
    ir.functions.foreach { f =>
      require(f.id.value >= 0 && f.module.nonEmpty && f.chirrtl.nonEmpty,
        "invalid function identity or body")
      require(f.inputs.nonEmpty && f.inputClasses.size == f.inputs.size && f.inputClasses.forall(_.nonEmpty) && f.outputClass.nonEmpty,
        "invalid function capture metadata")
      require(f.source.file.nonEmpty && f.source.line > 0 && f.source.column.forall(_ > 0), "invalid function source")
      (f.inputs :+ f.output).foreach(l => require(l == StorageLayout(l.shape), "invalid function layout"))
    }
    val functions = ir.functions.map(f => f.id -> f).toMap
    def function(id: FunctionId, params: Vector[Operand], input: StorageType = ir.entry.shape): StorageFunctionDef = {
      val f = functions.getOrElse(id, throw new IllegalArgumentException(s"unresolved function $id"))
      require(f.inputs.map(_.shape) == Vector(input) ++ params.map(operand), "function signature mismatch")
      f
    }
    require(ir.operations.map(_.id).distinct.size == ir.operations.size, "duplicate operation ID")
    require(ir.operations.map(_.ordinal) == ir.operations.indices.toVector, "non-contiguous operation order")
    val resultOwners = scala.collection.mutable.Map.empty[ValueId, OpId]
    def result(owner: OpId, id: ValueId, expected: StorageType): Unit = {
      require(tpe(id) == expected && resultOwners.put(id, owner).isEmpty,
        "invalid or multiply defined operation result")
    }
    def guard(g: Operand): Unit = require(operand(g) == UIntType(1), "guard must be one bit")
    def index(i: Operand): Unit = require(operand(i).isInstanceOf[UIntType], "index must be unsigned")
    def field(path: Option[Vector[FieldStep]]): StorageType = path match {
      case Some(p) => require(p.nonEmpty, "field writes must select a member"); StorageLayout.field(ir.entry, p)._1
      case None => ir.entry.shape
    }
    ir.operations.foreach { op =>
      require(op.id.value >= 0 && op.source.file.nonEmpty && op.source.line > 0, "invalid operation metadata")
      require(op.source.column.forall(_ > 0), "invalid source column")
      op match {
        case ReadOp(id, _, i, r, _) =>
          index(i); result(id, r, ir.entry.shape)
          require(values(r).binding match { case ReadResultValue(`id`, _) => true; case _ => false },
            "read result anchor mismatch")
        case WriteOp(_, _, g, i, v, _) => guard(g); index(i); require(operand(v) == ir.entry.shape)
        case ReadFieldOp(id, _, i, path, r, _) =>
          index(i); result(id, r, field(Some(path)))
          require(values(r).binding match { case ReadResultValue(`id`, _) => true; case _ => false },
            "field read result anchor mismatch")
        case WriteFieldOp(_, _, g, i, p, v, _) => guard(g); index(i); require(operand(v) == field(Some(p)))
        case CamQueryOp(id, _, query, p, params, rs, _, enabled) =>
          enabled.foreach(guard)
          require(enabled.isEmpty || query == AnyMatch || query == HitVector,
            "explicit enable requires a mask or scalar query")
          require(function(p, params).output.shape == UIntType(1))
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
                result(id, pair(0), ir.entry.shape)
                result(id, pair(1), UIntType(1))
              }
          }
        case CamWriteOp(_, _, g, p, params, path, v, _) =>
          guard(g); require(function(p, params).output.shape == UIntType(1)); require(operand(v) == field(path))
        case UpdateOp(_, _, g, transform, _) => guard(g); require(function(transform, Vector.empty).output.shape == ir.entry.shape)
        case UpdateFieldOp(_, _, g, path, transform, _) =>
          guard(g)
          val tpe = field(Some(path))
          require(function(transform, Vector.empty, tpe).output.shape == tpe, "field update result type mismatch")
        case ForeachOp(id, _, transform, rs, _) =>
          require(rs.size == ir.entries)
          val output = function(transform, Vector.empty).output.shape
          rs.foreach(result(id, _, output))
        case ForeachFieldOp(id, _, path, transform, rs, _) =>
          require(rs.size == ir.entries)
          val output = function(transform, Vector.empty, field(Some(path))).output.shape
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
