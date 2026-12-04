// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

object StorageFunctionQueries {
  def name(storage: StorageId, op: OpId): String = s"intention_storage_query_${storage.value}_${op.value}"
  private[IntentionModel] def cpp(ir: StorageIR,
    functions: Map[FunctionId, StorageCompiledFunction] = Map.empty): String = ir.operations.collect {
    case op: ForeachOp => emit(ir, op.id, op.transform, Vector.empty, op.results, None, false,
      functions.get(op.transform).exists(_.columns))
    case op: CamQueryOp => emit(ir, op.id, op.predicate, op.params, op.results, Some(op.query),
      functions.get(op.predicate).exists(_.plan.nonEmpty), functions.get(op.predicate).exists(_.columns))
  }.mkString("\n")
  private def emit(
    ir: StorageIR, op: OpId, function: FunctionId, params: Vector[Operand],
    results: Vector[ValueId], query: Option[CamQuery], filtered: Boolean, columns: Boolean
  ): String = {
    val types = ir.values.map(v => v.id -> v.tpe).toMap
    val widths = results.map(r => StorageLayout.width(types(r)))
    val packing = StorageQueryPacking(widths)
    val arguments = params.indices.map(i => s", unsigned long long parameter_$i").mkString +
      (0 until packing.words).map(i => s", unsigned long long *word_$i").mkString
    val values = Map(
      "storage" -> s"storage_${ir.id.value}[epoch != 0]",
      "callback" -> (StorageFunctionCpp.name(function) + (if (filtered) "_residual" else "") +
        (if (columns) "_columns{}" else "")),
      "parameters" -> params.indices.map(i => s", parameter_$i").mkString,
      "width" -> widths.head.toString,
      "clear" -> (0 until packing.words).map(i => s"*word_$i = 0;").mkString("\n"),
      "cases" -> (0 until packing.words).map(i => s"case $i: *word_$i |= bits; break;").mkString("\n"),
      "outputs" -> (0 until packing.words).map(i =>
        s"*word_$i = Model_${ir.id.value}::maskWord<$i>(mask);").mkString("\n"),
      "filter" -> (if (filtered) s"intention_candidates_${function.value}{}(storage_${ir.id.value}[epoch != 0]" +
        params.indices.map(i => s", parameter_$i").mkString + "), " else ""),
      "suffix" -> (if (filtered) "Filtered" else "")
    )
    val (template, bindings) = query match {
      case None => "foreach" -> values
      case Some(AnyMatch) => "camAny" -> values
      case Some(HitVector) => "camHitVector" -> values
      case Some(HitIndices) => "camHitIndices" -> values
      case Some(ReadMatches(n)) => "camRead" -> (values + ("maxHits" -> n.toString))
    }
    StorageFunctionQueryTemplates.render("function", Map(
      "name" -> name(ir.id, op), "arguments" -> arguments,
      "body" -> StorageFunctionQueryTemplates.render(template, bindings)
    ))
  }
}

private object StorageFunctionQueryTemplates {
  private val packing = """${clear}
    |  *overflow = 0;
    |  std::size_t word = 0;
    |  unsigned shift = 0;
    |  const auto append = [&](std::uint64_t value, unsigned width) {
    |    if (shift + width > 64) { ++word; shift = 0; }
    |    const auto bits = (value & intention::mask(width)) << shift;
    |    switch (word) {
    |      ${cases}
    |    }
    |    shift += width;
    |  };
    |  ${consume}""".stripMargin

  private def packed(consume: String): String = packing.replace("${consume}", consume)

  private val templates = Map(
    "function" -> """extern "C" void ${name}(svBit epoch${arguments}, svBit *overflow) {
      |  ${body}
      |}""".stripMargin,
    "foreach" -> packed("""${storage}.foreachInto(${callback},
      |  [&](std::size_t, std::uint64_t value) { append(value, ${width}); }${parameters});""".stripMargin),
    "camAny" -> packed("append(${storage}.camAny${suffix}(${filter}${callback}${parameters}), 1);"),
    "camHitVector" -> """const auto mask = ${storage}.camHitMask${suffix}(${filter}${callback}${parameters});
      |  ${outputs}
      |  *overflow = 0;""".stripMargin,
    "camHitIndices" -> packed("""${storage}.camHitIdxInto${suffix}(${filter}${callback},
      |  [&](std::size_t, std::uint64_t value) { append(value, ${width}); }${parameters});""".stripMargin),
    "camRead" -> packed("""*overflow = ${storage}.camReadInto${suffix}<${maxHits}>(${filter}${callback},
      |  [&](std::size_t, std::uint64_t value, bool hit) {
      |    append(value, ${width}); append(hit, 1);
      |  }${parameters});""".stripMargin)
  )

  private val placeholder = """\$\{(\w+)\}""".r
  def render(name: String, values: Map[String, String]): String =
    placeholder.replaceAllIn(templates(name), m => java.util.regex.Matcher.quoteReplacement(values(m.group(1))))
}
