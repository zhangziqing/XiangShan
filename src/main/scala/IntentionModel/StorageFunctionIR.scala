// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

import firrtl.{ir => F}

/** Upgrade the canonical packed input declaration in old saved descriptors.
  * New captures already carry this type. The old body and its source locations
  * remain untouched; a typed port and one packing node restore its original ABI.
  */
private[IntentionModel] object StorageFunctionIR {
  private def tpe(shape: StorageType): F.Type = shape match {
    case UIntType(w) => F.UIntType(F.IntWidth(w))
    case SIntType(w) => F.SIntType(F.IntWidth(w))
    case BundleType(fields) => F.BundleType(fields.reverse.map { case (name, child) =>
      F.Field(name, F.Default, tpe(child))
    })
    case VecType(size, child) => F.VectorType(tpe(child), size)
  }

  def importEntry(f: StorageFunctionDef): StorageFunctionDef = {
    val declaration = "(?m)^([ \t]*)input ([A-Za-z_][A-Za-z0-9_]*) : ([^\r\n]+)$".r
      .findFirstMatchIn(f.chirrtl).getOrElse(
        throw new IllegalArgumentException("function IR requires Entry argument_0"))
    val declared = declaration.group(3).split(" @\\[", 2).head.trim
    val expected = tpe(f.inputs.head.shape).serialize
    if (declared == expected) return f
    require(declared == s"UInt<${f.inputs.head.totalWidth}>", "function IR Entry type mismatch")
    val names = "[A-Za-z_][A-Za-z0-9_]*".r.findAllIn(f.chirrtl).toSet
    var entryName = "entry_typed"
    while (names(entryName)) entryName += "_"
    def pack(value: F.Expression, shape: StorageType): F.Expression = {
      def concat(values: Seq[F.Expression]): F.Expression = values.reduceLeft { (a, b) =>
        F.DoPrim(firrtl.PrimOps.Cat, Seq(a, b), Nil, F.UnknownType)
      }
      shape match {
        case _: UIntType => value
        case _: SIntType => F.DoPrim(firrtl.PrimOps.AsUInt, Seq(value), Nil, F.UnknownType)
        case BundleType(fields) => concat(fields.reverse.map { case (name, child) =>
          pack(F.SubField(value, name, tpe(child)), child)
        })
        case VecType(size, child) => concat((0 until size).reverse.map { i =>
          pack(F.SubIndex(value, i, tpe(child)), child)
        })
      }
    }
    val indent = declaration.group(1)
    val node = F.DefNode(F.NoInfo, declaration.group(2), pack(F.Reference(entryName), f.inputs.head.shape)).serialize
    // Place the node after the last port; declarations remain before statements.
    val port = "(?m)^[ \t]*(?:input|output) [^\r\n]+$".r.findAllMatchIn(f.chirrtl).toVector.last
    val typed = f.chirrtl.substring(0, declaration.start) +
      s"${indent}input $entryName : $expected" + f.chirrtl.substring(declaration.end, port.end) +
      s"\n$indent$node" + f.chirrtl.substring(port.end)
    f.copy(chirrtl = typed)
  }
}
