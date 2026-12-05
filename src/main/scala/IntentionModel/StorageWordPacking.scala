// SPDX-License-Identifier: MulanPSL-2.0
package IntentionModel

/** Explicit little-word-order transport; native C++ struct padding is never ABI. */
private[IntentionModel] object StorageWordPacking {
  final case class Word(name: String, value: String, width: Int)
  def words(width: Int): Int = { require(width > 0); (width + 63) / 64 }
  def expand(arguments: Vector[(String, Int)]): Vector[Word] = arguments.flatMap { case (name, width) =>
    require(width > 0, "transport width must be positive")
    if (width <= 64) Vector(Word(name, name, width))
    else (0 until words(width)).map { i =>
      val size = math.min(64, width - i * 64)
      Word(s"${name}_word_$i", s"$name[${i * 64 + size - 1}:${i * 64}]", size)
    }.toVector
  }
  def cppArguments(arguments: Vector[(String, Int)]): String = expand(arguments).map { word =>
    s", ${if (word.width == 1) "svBit" else "unsigned long long"} ${word.name}"
  }.mkString
  def aliases(arguments: Vector[(String, Int)]): String = arguments.collect {
    case (name, width) if width > 64 =>
      val values = (0 until words(width)).map(i => s"${name}_word_$i").mkString(", ")
      s"const auto $name = intention::Bits<$width>::from_words(std::array<std::uint64_t, ${words(width)}>{{$values}});"
  }.mkString("\n")
  def svArguments(arguments: Vector[(String, Int)]): String = expand(arguments).map { word =>
    s", input ${if (word.width == 1) "bit" else "longint unsigned"} ${word.name}"
  }.mkString
  def svValues(arguments: Vector[(String, Int)]): String = expand(arguments).map { word =>
    if (word.width == 1) s", ${word.value}" else s", 64'(${word.value})"
  }.mkString
  def constant(bits: BigInt, width: Int): String = {
    require(bits >= 0 && bits <= StorageLayout.mask(width), "constant does not fit transport width")
    if (width <= 64) s"UINT64_C(0x${bits.toString(16)})"
    else {
      val parts = (0 until words(width)).map(i => s"UINT64_C(0x${((bits >> (64 * i)) & StorageLayout.mask(64)).toString(16)})")
      s"intention::Bits<$width>::from_words(std::array<std::uint64_t, ${words(width)}>{{${parts.mkString(", ")}}})"
    }
  }
}
