// SPDX-License-Identifier: MulanPSL-2.0
#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <type_traits>

namespace intention {
constexpr std::uint64_t mask(unsigned width) {
  return width == 64 ? ~std::uint64_t{0} : (std::uint64_t{1} << width) - 1;
}

/** Layout and call order are fixed by the validated IR at code generation.
  * Reads observe committed state; the generated cycle function orders updates.
  */
template<std::size_t Words, unsigned... Bits> struct StorageBitmaps {
  std::array<std::array<std::uint64_t, Words>, sizeof...(Bits)> planes{};
};
template<std::size_t Words> struct StorageBitmaps<Words> {};

template<std::size_t Entries, unsigned Width, unsigned... BitmapBits>
class StorageModel : private StorageBitmaps<(Entries + 63) / 64, BitmapBits...> {
  static_assert(Entries > 0 && Width > 0 && Width <= 64, "invalid storage shape");
  static_assert(((BitmapBits < Width) && ...), "bitmap bit outside Entry");
public:
  using Entry = std::conditional_t<(Width <= 8), std::uint8_t,
    std::conditional_t<(Width <= 16), std::uint16_t,
    std::conditional_t<(Width <= 32), std::uint32_t, std::uint64_t>>>;
  using State = std::array<Entry, Entries>;
  using Mask = std::array<std::uint64_t, (Entries + 63) / 64>;
  static constexpr std::size_t MaskWords = (Entries + 63) / 64;
  static constexpr std::uint64_t tailMask() {
    return mask(Entries % 64 == 0 ? 64 : Entries % 64);
  }
  template<unsigned Bit> static constexpr std::size_t bitmapPosition() {
    static_assert(((Bit == BitmapBits) || ...), "bitmap was not materialized");
    constexpr std::array<unsigned, sizeof...(BitmapBits)> offsets{BitmapBits...};
    for (std::size_t i = 0; i < offsets.size(); ++i)
      if (offsets[i] == Bit) return i;
    return offsets.size();
  }
  template<unsigned Bit> const Mask &bitmap() const {
    return this->planes[bitmapPosition<Bit>()];
  }
private:
  State state_{};
  template<unsigned Offset, unsigned FieldWidth, unsigned Bit>
  void updateBitmap(std::size_t index, std::uint64_t value) {
    if constexpr (Bit >= Offset && Bit < Offset + FieldWidth) {
      auto &word = this->planes[bitmapPosition<Bit>()][index / 64];
      const auto selected = std::uint64_t{1} << (index % 64);
      word = (word & ~selected) | (((value >> Bit) & 1) << (index % 64));
    }
  }
public:
  std::uint64_t read(std::uint64_t index) const {
    return index < Entries ? state_[static_cast<std::size_t>(index)] : 0;
  }
  template<class Function, class Consumer, class... Parameters>
  void foreachInto(Function function, Consumer consume, Parameters... parameters) const {
    for (std::size_t i = 0; i < Entries; ++i) consume(i, function(read(i), parameters...));
  }
  template<class Consumer> bool visitCandidates(const Mask &candidates, Consumer consume) const {
    for (std::size_t word = 0; word < MaskWords; ++word) {
      auto remaining = candidates[word] & (word + 1 == MaskWords ? tailMask() : ~std::uint64_t{0});
      while (remaining != 0) {
        const auto bit = static_cast<unsigned>(__builtin_ctzll(remaining));
        remaining &= remaining - 1;
        if (consume(word * 64 + bit)) return true;
      }
    }
    return false;
  }
  template<class Predicate, class... Parameters>
  bool camAnyFiltered(const Mask &candidates, Predicate predicate, Parameters... parameters) const {
    return visitCandidates(candidates, [&](std::size_t i) { return predicate(read(i), parameters...) != 0; });
  }
  template<class Predicate, class... Parameters>
  Mask camHitMaskFiltered(const Mask &candidates, Predicate predicate, Parameters... parameters) const {
    Mask result{};
    visitCandidates(candidates, [&](std::size_t i) {
      result[i / 64] |= std::uint64_t(predicate(read(i), parameters...) != 0) << (i % 64);
      return false;
    });
    return result;
  }
  template<class Predicate, class Consumer, class... Parameters>
  void camHitIdxIntoFiltered(const Mask &candidates, Predicate predicate,
                            Consumer consume, Parameters... parameters) const {
    std::size_t rank = 0;
    visitCandidates(candidates, [&](std::size_t i) {
      if (predicate(read(i), parameters...) != 0) consume(rank++, i);
      return false;
    });
    while (rank < Entries) consume(rank++, Entries);
  }
  template<std::size_t MaxHits, class Predicate, class Consumer, class... Parameters>
  bool camReadIntoFiltered(const Mask &candidates, Predicate predicate,
                           Consumer consume, Parameters... parameters) const {
    static_assert(MaxHits > 0 && MaxHits <= Entries, "invalid CAM hit bound");
    std::size_t rank = 0;
    bool overflow = false;
    visitCandidates(candidates, [&](std::size_t i) {
      if (predicate(read(i), parameters...) != 0) {
        if (rank == MaxHits) overflow = true;
        else consume(rank++, read(i), true);
      }
      return false;
    });
    while (rank < MaxHits) consume(rank++, 0, false);
    return overflow;
  }
  template<unsigned Offset, unsigned FieldWidth, class Predicate, class... Parameters>
  void camWriteFiltered(const StorageModel &current, const Mask &candidates, bool enabled,
                        std::uint64_t value, Predicate predicate, Parameters... parameters) {
    if (!enabled) return;
    current.visitCandidates(candidates, [&](std::size_t i) {
      write<Offset, FieldWidth>(predicate(current.read(i), parameters...) != 0, i, value);
      return false;
    });
  }
  template<class Function>
  std::array<std::uint64_t, Entries> foreach(Function function) const {
    std::array<std::uint64_t, Entries> result{};
    foreachInto(function, [&](std::size_t i, std::uint64_t value) { result[i] = value; });
    return result;
  }
  template<class Function>
  void update(const StorageModel &current, bool enabled, Function function) {
    if (!enabled) return;
    for (std::size_t i = 0; i < Entries; ++i) write<0, Width>(true, i, function(current.read(i)));
  }
  template<class Predicate, class... Parameters>
  bool camAny(Predicate predicate, Parameters... parameters) const {
    for (std::size_t i = 0; i < Entries; ++i)
      if (predicate(read(i), parameters...) != 0) return true;
    return false;
  }
  template<class Predicate, class... Parameters>
  std::array<bool, Entries> camHitVec(Predicate predicate, Parameters... parameters) const {
    std::array<bool, Entries> result{};
    for (std::size_t i = 0; i < Entries; ++i) result[i] = predicate(read(i), parameters...) != 0;
    return result;
  }
  template<class Predicate, class... Parameters>
  std::array<std::uint64_t, (Entries + 63) / 64>
  camHitMask(Predicate predicate, Parameters... parameters) const {
    std::array<std::uint64_t, (Entries + 63) / 64> result{};
    for (std::size_t i = 0; i < Entries; ++i)
      result[i / 64] |= std::uint64_t(predicate(read(i), parameters...) != 0) << (i % 64);
    return result;
  }
  template<class Predicate, class Consumer, class... Parameters>
  void camHitIdxInto(Predicate predicate, Consumer consume, Parameters... parameters) const {
    std::size_t rank = 0;
    for (std::size_t i = 0; i < Entries; ++i)
      if (predicate(read(i), parameters...) != 0) consume(rank++, i);
    while (rank < Entries) consume(rank++, Entries);
  }
  template<class Predicate, class... Parameters>
  std::array<std::uint64_t, Entries> camHitIdx(Predicate predicate, Parameters... parameters) const {
    std::array<std::uint64_t, Entries> result{};
    camHitIdxInto(predicate, [&](std::size_t rank, std::uint64_t index) { result[rank] = index; }, parameters...);
    return result;
  }
  template<std::size_t MaxHits> struct Matches {
    std::array<std::uint64_t, MaxHits> values{};
    std::array<bool, MaxHits> hits{};
    bool overflow = false;
  };
  template<std::size_t MaxHits, class Predicate, class Consumer, class... Parameters>
  bool camReadInto(Predicate predicate, Consumer consume, Parameters... parameters) const {
    static_assert(MaxHits > 0 && MaxHits <= Entries, "invalid CAM hit bound");
    bool overflow = false;
    std::size_t rank = 0;
    for (std::size_t i = 0; i < Entries; ++i) {
      if (predicate(read(i), parameters...) == 0) continue;
      if (rank == MaxHits) { overflow = true; continue; }
      consume(rank++, read(i), true);
    }
    while (rank < MaxHits) consume(rank++, 0, false);
    return overflow;
  }
  template<std::size_t MaxHits, class Predicate, class... Parameters>
  Matches<MaxHits> camRead(Predicate predicate, Parameters... parameters) const {
    Matches<MaxHits> result;
    result.overflow = camReadInto<MaxHits>(predicate, [&](std::size_t rank, std::uint64_t value, bool hit) {
      result.values[rank] = value; result.hits[rank] = hit;
    }, parameters...);
    return result;
  }
  template<unsigned Offset, unsigned FieldWidth, class Predicate, class... Parameters>
  void camWrite(const StorageModel &current, bool enabled, std::uint64_t value,
                Predicate predicate, Parameters... parameters) {
    if (!enabled) return;
    for (std::size_t i = 0; i < Entries; ++i)
      write<Offset, FieldWidth>(predicate(current.read(i), parameters...) != 0, i, value);
  }
  template<unsigned Offset, unsigned FieldWidth>
  void write(bool enabled, std::uint64_t index, std::uint64_t value) {
    static_assert(FieldWidth > 0 && Offset + FieldWidth <= Width, "invalid storage field");
    if (!enabled || index >= Entries) return;
    auto &word = state_[static_cast<std::size_t>(index)];
    constexpr auto field = mask(FieldWidth);
    if (Offset == 0 && FieldWidth == Width) {
      word = static_cast<Entry>(value & field);
    } else {
      constexpr auto shifted = field << Offset;
      word = static_cast<Entry>((std::uint64_t{word} & ~shifted) | ((value & field) << Offset));
    }
    (updateBitmap<Offset, FieldWidth, BitmapBits>(static_cast<std::size_t>(index), word), ...);
  }
};

} // namespace intention
