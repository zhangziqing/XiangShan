// SPDX-License-Identifier: MulanPSL-2.0
#pragma once

#include <array>
#include <bitset>
#include <cstddef>
#include <cstdint>
#include <tuple>
#include <type_traits>
#include <utility>

namespace intention {
/** Remap a field-local callback's scalar columns without exposing other members. */
template<std::size_t First, std::size_t Count, class Columns> struct StorageFieldView {
  const Columns &columns;
  template<std::size_t Field> std::uint64_t field(std::size_t index) const {
    static_assert(Field < Count, "field callback accesses an unrelated member");
    return columns.template field<First + Field>(index);
  }
  std::uint64_t read(std::uint64_t index) const {
    return columns.template readField<First, Count>(index);
  }
};
template<std::size_t First, std::size_t Count, class Function> struct StorageFieldFunction {
  template<class Columns>
  std::uint64_t operator()(const Columns &columns, std::size_t index) const {
    return Function{}(StorageFieldView<First, Count, Columns>{columns}, index);
  }
};

template<class, class Predicate, class State, class... Parameters>
struct StorageHasCandidates : std::false_type {};
template<class Predicate, class State, class... Parameters>
struct StorageHasCandidates<std::void_t<decltype(std::declval<Predicate>().candidates(
  std::declval<const State &>(), std::declval<Parameters>()...))>,
  Predicate, State, Parameters...> : std::true_type {};

constexpr std::uint64_t mask(unsigned width) {
  return width == 64 ? ~std::uint64_t{0} : (std::uint64_t{1} << width) - 1;
}

/** Layout and call order are fixed by the validated IR at code generation.
  * Reads observe committed state; the generated cycle function orders updates.
  */
template<unsigned Width>
using StorageScalar = std::conditional_t<(Width <= 8), std::uint8_t,
  std::conditional_t<(Width <= 16), std::uint16_t,
  std::conditional_t<(Width <= 32), std::uint32_t, std::uint64_t>>>;

template<std::size_t Entries, unsigned Width>
using StorageColumn = std::conditional_t<Width == 1, std::bitset<Entries>,
  std::array<StorageScalar<Width>, Entries>>;

template<std::size_t Entries, unsigned... FieldWidths>
class StorageModel {
  static constexpr unsigned Width = (FieldWidths + ... + 0);
  static_assert(Entries > 0 && sizeof...(FieldWidths) > 0 && Width <= 64,
                "invalid storage shape");
  static_assert(((FieldWidths > 0 && FieldWidths <= 64) && ...), "invalid field width");
  using Fields = std::index_sequence_for<std::integral_constant<unsigned, FieldWidths>...>;
public:
  using State = std::tuple<StorageColumn<Entries, FieldWidths>...>;
  using Mask = std::bitset<Entries>;
  static constexpr std::size_t MaskWords = (Entries + 63) / 64;
  template<std::size_t Field> static constexpr unsigned fieldOffset() {
    constexpr unsigned widths[]{FieldWidths...};
    static_assert(Field < sizeof...(FieldWidths), "invalid column");
    unsigned offset = 0;
    for (std::size_t i = 0; i < Field; ++i) offset += widths[i];
    return offset;
  }
  template<std::size_t Field> const auto &column() const { return std::get<Field>(state_); }
  template<std::size_t Field> std::uint64_t field(std::size_t index) const {
    return index < Entries ? std::uint64_t(column<Field>()[index]) : 0;
  }
  template<std::size_t Word> static std::uint64_t maskWord(const Mask &value) {
    static_assert(Word < MaskWords, "invalid mask word");
    if constexpr (Entries <= 64) return value.to_ullong();
    else return ((value >> (Word * 64)) & Mask{~std::uint64_t{0}}).to_ullong();
  }
private:
  State state_{};
  template<std::size_t... Field>
  std::uint64_t gather(std::size_t index, std::index_sequence<Field...>) const {
    return ((field<Field>(index) << fieldOffset<Field>()) | ...);
  }
  template<std::size_t First, std::size_t... Field>
  std::uint64_t gatherField(std::uint64_t index, std::index_sequence<Field...>) const {
    return ((field<First + Field>(index) << (fieldOffset<First + Field>() - fieldOffset<First>())) | ...);
  }
  template<unsigned Offset, unsigned FieldWidth, std::size_t Field>
  void scatter(std::size_t index, std::uint64_t value) {
    constexpr unsigned widths[]{FieldWidths...};
    constexpr unsigned begin = fieldOffset<Field>();
    constexpr unsigned end = begin + widths[Field];
    constexpr unsigned low = Offset > begin ? Offset : begin;
    constexpr unsigned high = Offset + FieldWidth < end ? Offset + FieldWidth : end;
    if constexpr (low < high) {
      constexpr auto selected = mask(high - low) << (low - begin);
      auto bits = (value >> (low - Offset)) & mask(high - low);
      auto &values = std::get<Field>(state_);
      values[index] = static_cast<StorageScalar<widths[Field]>>(
        (field<Field>(index) & ~selected) | (bits << (low - begin)));
    }
  }
  template<unsigned Offset, unsigned FieldWidth, std::size_t... Field>
  void scatter(std::size_t index, std::uint64_t value, std::index_sequence<Field...>) {
    (scatter<Offset, FieldWidth, Field>(index, value), ...);
  }
  template<class Function, class... Parameters>
  std::uint64_t invoke(Function function, std::size_t index, Parameters... parameters) const {
    return function(*this, index, parameters...);
  }
  template<std::size_t Word, class Consumer>
  bool visitWord(const Mask &candidates, Consumer &consume) const {
    auto remaining = maskWord<Word>(candidates);
    while (remaining != 0) {
      const auto bit = static_cast<unsigned>(__builtin_ctzll(remaining));
      remaining &= remaining - 1;
      if (consume(Word * 64 + bit)) return true;
    }
    return false;
  }
  template<class Consumer, std::size_t... Word>
  bool visitWords(const Mask &candidates, Consumer &consume, std::index_sequence<Word...>) const {
    return (visitWord<Word>(candidates, consume) || ...);
  }
public:
  std::uint64_t read(std::uint64_t index) const {
    return gather(index, Fields{});
  }
  template<std::size_t First, std::size_t Count>
  std::uint64_t readField(std::uint64_t index) const {
    static_assert(Count > 0 && First + Count <= sizeof...(FieldWidths), "invalid storage field");
    return gatherField<First>(index, std::make_index_sequence<Count>{});
  }
  template<class Function, class Consumer, class... Parameters>
  void foreachInto(Function function, Consumer consume, Parameters... parameters) const {
    for (std::size_t i = 0; i < Entries; ++i) consume(i, invoke(function, i, parameters...));
  }
  template<class Consumer> bool visitCandidates(const Mask &candidates, Consumer consume) const {
    return visitWords(candidates, consume, std::make_index_sequence<MaskWords>{});
  }
  template<class Predicate, class... Parameters>
  bool camAnyFiltered(const Mask &candidates, Predicate predicate, Parameters... parameters) const {
    return visitCandidates(candidates, [&](std::size_t i) { return invoke(predicate, i, parameters...) != 0; });
  }
  template<class Predicate, class... Parameters>
  Mask camHitMaskFiltered(const Mask &candidates, Predicate predicate, Parameters... parameters) const {
    Mask result{};
    visitCandidates(candidates, [&](std::size_t i) {
      result[i] = invoke(predicate, i, parameters...) != 0;
      return false;
    });
    return result;
  }
  template<class Predicate, class Consumer, class... Parameters>
  void camHitIdxIntoFiltered(const Mask &candidates, Predicate predicate,
                            Consumer consume, Parameters... parameters) const {
    std::size_t rank = 0;
    visitCandidates(candidates, [&](std::size_t i) {
      if (invoke(predicate, i, parameters...) != 0) consume(rank++, i);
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
      if (invoke(predicate, i, parameters...) != 0) {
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
      write<Offset, FieldWidth>(current.invoke(predicate, i, parameters...) != 0, i, value);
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
    for (std::size_t i = 0; i < Entries; ++i) write<0, Width>(true, i, current.invoke(function, i));
  }
  template<unsigned Offset, unsigned FieldWidth, class Function>
  void updateField(const StorageModel &current, bool enabled, Function function) {
    if (!enabled) return;
    for (std::size_t i = 0; i < Entries; ++i)
      write<Offset, FieldWidth>(true, i, current.invoke(function, i));
  }
  template<class Predicate, class... Parameters>
  bool camAny(Predicate predicate, Parameters... parameters) const {
    if constexpr (StorageHasCandidates<void, Predicate, StorageModel, Parameters...>::value)
      return camAnyFiltered(predicate.candidates(*this, parameters...), predicate, parameters...);
    for (std::size_t i = 0; i < Entries; ++i)
      if (invoke(predicate, i, parameters...) != 0) return true;
    return false;
  }
  template<class Predicate, class... Parameters>
  std::array<bool, Entries> camHitVec(Predicate predicate, Parameters... parameters) const {
    std::array<bool, Entries> result{};
    if constexpr (StorageHasCandidates<void, Predicate, StorageModel, Parameters...>::value) {
      const auto hits = camHitMask(predicate, parameters...);
      for (std::size_t i = 0; i < Entries; ++i) result[i] = hits[i];
      return result;
    }
    for (std::size_t i = 0; i < Entries; ++i) result[i] = invoke(predicate, i, parameters...) != 0;
    return result;
  }
  template<class Predicate, class... Parameters>
  Mask camHitMask(Predicate predicate, Parameters... parameters) const {
    if constexpr (StorageHasCandidates<void, Predicate, StorageModel, Parameters...>::value)
      return camHitMaskFiltered(predicate.candidates(*this, parameters...), predicate, parameters...);
    Mask result{};
    for (std::size_t i = 0; i < Entries; ++i)
      result[i] = invoke(predicate, i, parameters...) != 0;
    return result;
  }
  template<class Predicate, class Consumer, class... Parameters>
  void camHitIdxInto(Predicate predicate, Consumer consume, Parameters... parameters) const {
    if constexpr (StorageHasCandidates<void, Predicate, StorageModel, Parameters...>::value)
      return camHitIdxIntoFiltered(predicate.candidates(*this, parameters...), predicate, consume, parameters...);
    std::size_t rank = 0;
    for (std::size_t i = 0; i < Entries; ++i)
      if (invoke(predicate, i, parameters...) != 0) consume(rank++, i);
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
    if constexpr (StorageHasCandidates<void, Predicate, StorageModel, Parameters...>::value)
      return camReadIntoFiltered<MaxHits>(predicate.candidates(*this, parameters...), predicate, consume, parameters...);
    static_assert(MaxHits > 0 && MaxHits <= Entries, "invalid CAM hit bound");
    bool overflow = false;
    std::size_t rank = 0;
    for (std::size_t i = 0; i < Entries; ++i) {
      if (invoke(predicate, i, parameters...) == 0) continue;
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
    if constexpr (StorageHasCandidates<void, Predicate, StorageModel, Parameters...>::value)
      return camWriteFiltered<Offset, FieldWidth>(current, predicate.candidates(current, parameters...),
        true, value, predicate, parameters...);
    for (std::size_t i = 0; i < Entries; ++i)
      write<Offset, FieldWidth>(current.invoke(predicate, i, parameters...) != 0, i, value);
  }
  template<unsigned Offset, unsigned FieldWidth>
  void write(bool enabled, std::uint64_t index, std::uint64_t value) {
    static_assert(FieldWidth > 0 && Offset + FieldWidth <= Width, "invalid storage field");
    if (!enabled || index >= Entries) return;
    scatter<Offset, FieldWidth>(static_cast<std::size_t>(index), value, Fields{});
  }
};

} // namespace intention
