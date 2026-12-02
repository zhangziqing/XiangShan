// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

object StorageFunctionQueries {
  def name(storage: StorageId, op: OpId): String = s"intention_storage_query_${storage.value}_${op.value}"
  def cpp(ir: StorageIR): String = ir.operations.collect {
    case op: ForeachOp => emit(ir, op.id, op.transform, Vector.empty, op.results, None)
    case op: CamQueryOp => emit(ir, op.id, op.predicate, op.params, op.results, Some(op.query))
  }.mkString("\n")
  private def emit(
    ir: StorageIR, op: OpId, function: FunctionId, params: Vector[Operand],
    results: Vector[ValueId], query: Option[CamQuery]
  ): String = {
    val types = ir.values.map(v => v.id -> v.tpe).toMap
    val widths = results.map(r => StorageLayout.width(types(r)))
    val packing = StorageQueryPacking(widths)
    val args = params.indices.map(i => s", unsigned long long parameter_$i").mkString +
      (0 until packing.words).map(i => s", unsigned long long *word_$i").mkString
    val parameters = params.indices.map(i => s", parameter_$i").mkString
    val clear = (0 until packing.words).map(i => s"*word_$i = 0;").mkString("\n")
    val words = (0 until packing.words).map(i => s"case $i: *word_$i |= bits; break;").mkString("\n")
    val storage = s"storage_${ir.id.value}[epoch != 0]"
    val callback = StorageFunctionCpp.name(function)
    val consume = query match {
      case Some(AnyMatch) => s"append($storage.camAny($callback$parameters), 1);"
      case Some(ReadMatches(n)) =>
        s"""*overflow = $storage.camReadInto<$n>($callback,
           |  [&](std::size_t, std::uint64_t value, bool hit) {
           |    append(value, ${widths.head}); append(hit, 1);
           |  }$parameters);""".stripMargin
      case _ =>
        val method = if (query.contains(HitIndices)) "camHitIdxInto" else "foreachInto"
        s"""$storage.$method($callback,
           |  [&](std::size_t, std::uint64_t value) { append(value, ${widths.head}); }$parameters);""".stripMargin
    }
    val body = if (query.contains(HitVector)) {
      val outputs = (0 until packing.words).map(i => s"*word_$i = mask[$i];").mkString("\n")
      s"""const auto mask = $storage.camHitMask($callback$parameters);
         |  $outputs
         |  *overflow = 0;""".stripMargin
    } else {
      s"""$clear
         |  *overflow = 0;
         |  std::size_t word = 0;
         |  unsigned shift = 0;
         |  const auto append = [&](std::uint64_t value, unsigned width) {
         |    if (shift + width > 64) { ++word; shift = 0; }
         |    const auto bits = (value & intention::mask(width)) << shift;
         |    switch (word) {
         |      $words
         |    }
         |    shift += width;
         |  };
         |  $consume""".stripMargin
    }
    s"""extern "C" void ${name(ir.id, op)}(svBit epoch$args, svBit *overflow) {
       |  $body
       |}""".stripMargin
  }
}
