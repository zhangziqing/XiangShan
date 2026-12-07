// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

object StorageFunctionQueries {
  def name(storage: StorageId, op: OpId): String = s"intention_storage_query_${storage.value}_${op.value}"
  private[IntentionModel] def cpp(ir: StorageIR): String = ir.operations.collect {
    case op: ForeachOp => emit(ir, op.id, op.transform, op.params, op.results, None)
    case op: CamQueryOp => emit(ir, op.id, op.predicate, op.params, op.results, Some(op.query))
  }.mkString("\n")
  private def emit(
    ir: StorageIR, op: OpId, function: FunctionId, params: Vector[Operand],
    results: Vector[ValueId], query: Option[CamQuery]
  ): String = {
    val types = ir.values.map(v => v.id -> v.tpe).toMap
    val widths = results.map(r => StorageLayout.width(types(r)))
    val packing = StorageFunctionCompiler.bridge(ujson.Obj(
      "kind" -> "query", "storage" -> ir.id.value, "op" -> op.value,
      "function" -> function.value, "results" -> ujson.Arr.from(widths)))
    val parameterWidths = params.zipWithIndex.map { case (p, i) => s"parameter_$i" -> StorageLayout.width(types(p.value)) }
    val arguments = StorageWordPacking.cppArguments(parameterWidths) +
      (0 until packing.words).map(i => s", unsigned long long *word_$i").mkString
    val values = Map(
      "storage" -> s"storage_${ir.id.value}[epoch != 0]",
      "aliases" -> StorageWordPacking.aliases(parameterWidths),
      "callback" -> (StorageFunctionCpp.name(function) + "_columns{}"),
      "parameters" -> params.indices.map(i => s", parameter_$i").mkString,
      "width" -> widths.head.toString,
      "clear" -> (0 until packing.words).map(i => s"*word_$i = 0;").mkString("\n"),
      "cases" -> (0 until packing.words).map(i => s"case $i: *word_$i |= bits; break;").mkString("\n"),
      "outputs" -> (0 until packing.words).map(i =>
        s"*word_$i = Model_${ir.id.value}::maskWord<$i>(mask);").mkString("\n")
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
      "body" -> (values("aliases") + "\n" + StorageFunctionQueryTemplates.render(template, bindings))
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
    |  [[maybe_unused]] const auto appendValue = [&](const auto &value, unsigned width) {
    |    if constexpr (std::is_integral_v<std::decay_t<decltype(value)>>) append(value, width);
    |    else for (unsigned i = 0; i < (width + 63) / 64; ++i)
    |      append(value.word(i), width - i * 64 < 64 ? width - i * 64 : 64);
    |  };
    |  ${consume}""".stripMargin

  private def packed(consume: String): String = packing.replace("${consume}", consume)

  private val templates = Map(
    "function" -> """extern "C" void ${name}(svBit epoch${arguments}, svBit *overflow) {
      |  ${body}
      |}""".stripMargin,
    "foreach" -> packed("""${storage}.foreachInto(${callback},
      |  [&](std::size_t, const auto &value) { appendValue(value, ${width}); }${parameters});""".stripMargin),
    "camAny" -> packed("append(${storage}.camAny(${callback}${parameters}), 1);"),
    "camHitVector" -> """const auto mask = ${storage}.camHitMask(${callback}${parameters});
      |  ${outputs}
      |  *overflow = 0;""".stripMargin,
    "camHitIndices" -> packed("""${storage}.camHitIdxInto(${callback},
      |  [&](std::size_t, std::uint64_t value) { append(value, ${width}); }${parameters});""".stripMargin),
    "camRead" -> packed("""*overflow = ${storage}.camReadInto<${maxHits}>(${callback},
      |  [&](std::size_t, const auto &value, bool hit) {
      |    appendValue(value, ${width}); append(hit, 1);
      |  }${parameters});""".stripMargin)
  )

  private val placeholder = """\$\{(\w+)\}""".r
  def render(name: String, values: Map[String, String]): String =
    placeholder.replaceAllIn(templates(name), m => java.util.regex.Matcher.quoteReplacement(values(m.group(1))))
}
