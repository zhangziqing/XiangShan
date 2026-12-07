// SPDX-License-Identifier: MulanPSL-2.0
#pragma once

#include <array>
#include <atomic>
#include <bitset>
#include <cstddef>
#include <cstdint>
#include <tuple>
#include <type_traits>
#include <unordered_map>
#include <utility>
#include <vector>

namespace intention {

template<unsigned Width, bool Signed> class Bits;
template<unsigned Width> using StorageValue = std::conditional_t<(Width <= 64), std::uint64_t, Bits<Width, false>>;
template<class, class Predicate, class State, class... Parameters>
struct StorageHasCandidates : std::false_type {};
template<class Predicate, class State, class... Parameters>
struct StorageHasCandidates<std::void_t<decltype(std::declval<Predicate>().candidates(
  std::declval<const State &>(), std::declval<Parameters>()...))>,
  Predicate, State, Parameters...> : std::true_type {};

template<class Predicate, class = void>
struct StoragePredicateFields : std::integral_constant<std::uint64_t, 0> {};
template<class Predicate>
struct StoragePredicateFields<Predicate, std::void_t<decltype(Predicate::indexed_fields)>>
  : std::integral_constant<std::uint64_t, Predicate::indexed_fields> {};
template<class... Predicates>
struct StorageIndexedFields : std::integral_constant<std::uint64_t,
  (StoragePredicateFields<Predicates>::value | ... | std::uint64_t{0})> {};


/** Generated field membership is independent of host word width. */
template<std::uint64_t Mask> struct StorageFieldMask {
  template<std::size_t Field> static constexpr bool contains() {
    if constexpr (Field < 64) return ((Mask >> Field) & 1) != 0;
    else return false;
  }
};
template<class Predicate, class = void> struct StoragePredicateFieldSet
  : StorageFieldMask<StoragePredicateFields<Predicate>::value> {};
template<class Predicate> struct StoragePredicateFieldSet<Predicate,
  std::void_t<decltype(Predicate::indexed(std::size_t{}))>> {
  template<std::size_t Field> static constexpr bool contains() { return Predicate::indexed(Field); }
};
template<class... Predicates> struct StorageIndexedFieldSet {
  template<std::size_t Field> static constexpr bool contains() {
    return (StoragePredicateFieldSet<Predicates>::template contains<Field>() || ... || false);
  }
};
template<class Set, std::size_t... Field>
constexpr bool storageHasIndices(std::index_sequence<Field...>) {
  return (Set::template contains<Field>() || ... || false);
}

constexpr std::uint64_t mask(unsigned width) {
  return width == 64 ? ~std::uint64_t{0} : (std::uint64_t{1} << width) - 1;
}

/** Layout and call order are fixed by the validated IR at code generation.
  * Reads observe committed state; the generated cycle function orders updates.
  */
template<unsigned Width>
using StorageScalar = std::conditional_t<(Width > 64), Bits<Width, false>,
  std::conditional_t<(Width <= 8), std::uint8_t, std::conditional_t<(Width <= 16), std::uint16_t,
  std::conditional_t<(Width <= 32), std::uint32_t, std::uint64_t>>>>;

template<std::size_t Entries, unsigned Width>
using StorageColumn = std::conditional_t<Width == 1, std::bitset<Entries>,
  std::array<StorageScalar<Width>, Entries>>;

/** Compatibility layout; CIRCT-generated layouts implement the same State API. */
template<unsigned... Widths> struct StorageFieldColumns {
  using FieldWidths = std::integer_sequence<unsigned, Widths...>;
  inline static constexpr std::array<unsigned, sizeof...(Widths)> widths{{Widths...}};
  template<std::size_t Entries> struct State {
    std::tuple<StorageColumn<Entries, Widths>...> columns{};
    template<std::size_t Field> const auto &column() const { return std::get<Field>(columns); }
    template<std::size_t Field> auto field(std::size_t index) const {
      return StorageValue<widths[Field]>{std::get<Field>(columns)[index]};
    }
    template<std::size_t Field, class Value> void set(std::size_t index, Value value) {
      std::get<Field>(columns)[index] = static_cast<StorageScalar<widths[Field]>>(value);
    }
  };
};

/** A value-to-indices multimap. Zero entries are implicit, including at reset.
  * Bucket order is private; the returned mask preserves ascending CAM priority.
  */
template<std::size_t Entries>
class StorageEqualityIndex {
  std::unordered_map<std::uint64_t, std::vector<std::size_t>> buckets_;
  std::array<std::size_t, Entries> positions_{};
  std::bitset<Entries> nonzero_{};
public:
  StorageEqualityIndex() = default;
  StorageEqualityIndex(const StorageEqualityIndex &) = delete;
  StorageEqualityIndex &operator=(const StorageEqualityIndex &) = delete;
  void replace(std::size_t index, std::uint64_t before, std::uint64_t after) {
    if (before == after) return;
    if (before != 0) {
      auto found = buckets_.find(before);
      auto &indices = found->second;
      const auto last = indices.back();
      indices[positions_[index]] = last;
      positions_[last] = positions_[index];
      indices.pop_back();
      if (indices.empty()) buckets_.erase(found);
    }
    if (after != 0) {
      auto &indices = buckets_[after];
      positions_[index] = indices.size();
      indices.push_back(index);
    }
    nonzero_[index] = after != 0;
  }
  std::bitset<Entries> equal(std::uint64_t value) const {
    if (value == 0) return ~nonzero_;
    std::bitset<Entries> matches;
    auto found = buckets_.find(value);
    if (found != buckets_.end())
      for (auto index : found->second) matches[index] = true;
    return matches;
  }
};

/** Only declared equality columns own indices. The journal describes changes
  * since assignment from parent; it contains each changed entry at most once.
  */
template<std::size_t Entries, class IndexedFields, bool HasIndices, unsigned... FieldWidths>
struct StorageIndexState {
  template<std::size_t... Field>
  static auto columns(std::index_sequence<Field...>) -> std::tuple<
    std::conditional_t<(FieldWidths > 1 && IndexedFields::template contains<Field>()),
      StorageEqualityIndex<Entries>, std::integral_constant<std::size_t, Field>>...>;
  decltype(columns(std::make_index_sequence<sizeof...(FieldWidths)>{})) equalities{};
  // Identity distinguishes independent objects even when their addresses recur.
  inline static std::atomic<std::uint64_t> identities{1};
  const std::uint64_t identity = identities.fetch_add(1, std::memory_order_relaxed);
  std::uint64_t version = 0, parentIdentity = 0, parentVersion = 0;
  using Index = StorageScalar<Entries <= 256 ? 8 : Entries <= 65536 ? 16 : 64>;
  std::array<Index, Entries> changed{};
  std::bitset<Entries> dirty{};
  std::size_t count = 0;
  void record(std::size_t index) {
    if (!dirty[index]) {
      dirty[index] = true;
      changed[count++] = static_cast<Index>(index);
    }
    ++version;
  }
};
template<std::size_t Entries, class IndexedFields, unsigned... FieldWidths>
struct StorageIndexState<Entries, IndexedFields, false, FieldWidths...> {};

template<std::size_t Entries, class Layout, class IndexedFields, unsigned... FieldWidths>
class StorageModelWithLayoutImpl : private StorageIndexState<Entries, IndexedFields,
  storageHasIndices<IndexedFields>(std::make_index_sequence<sizeof...(FieldWidths)>{}), FieldWidths...> {
  static constexpr unsigned Width = (FieldWidths + ... + 0);
  static_assert(Entries > 0 && sizeof...(FieldWidths) > 0,
                "invalid storage shape");
  static_assert(((FieldWidths > 0) && ...), "invalid field width");
  using Fields = std::index_sequence_for<std::integral_constant<unsigned, FieldWidths>...>;
  static constexpr bool HasIndices = storageHasIndices<IndexedFields>(Fields{});
  using Indices = StorageIndexState<Entries, IndexedFields, HasIndices, FieldWidths...>;
  template<std::size_t Field> static constexpr bool indexed() {
    constexpr unsigned widths[]{FieldWidths...};
    return widths[Field] > 1 && widths[Field] <= 64 && IndexedFields::template contains<Field>();
  }
public:
  using State = typename Layout::template State<Entries>;
  using Value = StorageValue<Width>;
  using Mask = std::bitset<Entries>;
  static constexpr std::size_t MaskWords = (Entries + 63) / 64;
  StorageModelWithLayoutImpl() = default;
  StorageModelWithLayoutImpl(const StorageModelWithLayoutImpl &current) { *this = current; }
  StorageModelWithLayoutImpl &operator=(const StorageModelWithLayoutImpl &current) {
    if (this == &current) return *this;
    if constexpr (HasIndices) {
      auto &next = static_cast<Indices &>(*this);
      const auto &source = static_cast<const Indices &>(current);
      // Consecutive cycle buffers share a known base. Synchronize only entries
      // changed in the committed version; never copy hash buckets or vectors.
      if (source.parentIdentity == next.identity && source.parentVersion == next.version) {
        for (std::size_t i = 0; i < source.count; ++i)
          synchronize(current, source.changed[i], Fields{});
      } else {
        // Independent snapshots/copies may have unrelated histories. Reconcile
        // the selected columns once; ordinary alternating cycles use the journal.
        for (std::size_t i = 0; i < Entries; ++i) synchronize(current, i, Fields{});
      }
      next.parentIdentity = source.identity;
      next.parentVersion = source.version;
      next.count = 0;
      next.dirty.reset();
      ++next.version;
    }
    state_ = current.state_;
    return *this;
  }
  template<std::size_t Field> static constexpr unsigned fieldOffset() {
    constexpr unsigned widths[]{FieldWidths...};
    static_assert(Field < sizeof...(FieldWidths), "invalid column");
    unsigned offset = 0;
    for (std::size_t i = 0; i < Field; ++i) offset += widths[i];
    return offset;
  }
  template<std::size_t Field> const auto &column() const { return state_.template column<Field>(); }
  template<std::size_t Field> auto field(std::size_t index) const {
    using Result = decltype(state_.template field<Field>(index));
    return index < Entries ? state_.template field<Field>(index) : Result{};
  }
  auto entry(std::size_t index) const { return Layout::unpack(Bits<Width, false>{read(index)}); }
  /** Keys use the field's unsigned bit representation, including SInt fields.
    * An out-of-width key cannot match. Queries never scan the entry columns.
    */
  template<std::size_t Field> Mask equal(std::uint64_t value) const {
    constexpr unsigned widths[]{FieldWidths...};
    static_assert(Field < sizeof...(FieldWidths), "invalid column");
    if ((value & ~mask(widths[Field])) != 0) return {};
    if constexpr (widths[Field] == 1)
      return value ? column<Field>() : ~column<Field>();
    else {
      static_assert(indexed<Field>(), "equality column was not declared by a predicate");
      return std::get<Field>(static_cast<const Indices &>(*this).equalities).equal(value);
    }
  }
  template<std::size_t Word> static std::uint64_t maskWord(const Mask &value) {
    static_assert(Word < MaskWords, "invalid mask word");
    if constexpr (Entries <= 64) return value.to_ullong();
    else return ((value >> (Word * 64)) & Mask{~std::uint64_t{0}}).to_ullong();
  }
private:
  State state_{};
  template<std::size_t... Field>
  void synchronize(const StorageModelWithLayoutImpl &current, std::size_t index,
                   std::index_sequence<Field...>) {
    ([&] {
      if constexpr (indexed<Field>())
        std::get<Field>(static_cast<Indices &>(*this).equalities).replace(
          index, field<Field>(index), current.template field<Field>(index));
    }(), ...);
  }
  template<std::size_t... Field>
  Value gather(std::size_t index, std::index_sequence<Field...>) const {
    if constexpr (Width <= 64) return ((field<Field>(index) << fieldOffset<Field>()) | ...);
    else {
      Value result;
      ((result = result | Value{field<Field>(index)}.shift_left(Bits<Width, false>{fieldOffset<Field>()})), ...);
      return result;
    }
  }
  template<unsigned Offset, unsigned FieldWidth, std::size_t Field, class Input>
  void scatter(std::size_t index, Input value) {
    constexpr unsigned widths[]{FieldWidths...};
    constexpr unsigned begin = fieldOffset<Field>();
    constexpr unsigned end = begin + widths[Field];
    constexpr unsigned low = Offset > begin ? Offset : begin;
    constexpr unsigned high = Offset + FieldWidth < end ? Offset + FieldWidth : end;
    if constexpr (low < high && (FieldWidth > 64 || widths[Field] > 64)) {
      using FieldValue = Bits<widths[Field], false>;
      const auto selected = FieldValue{~Bits<high - low, false>{0}}.shift_left(Bits<Width, false>{low - begin});
      const auto bits = Bits<FieldWidth, false>{value}.template slice<high - Offset - 1, low - Offset>();
      const FieldValue before{field<Field>(index)};
      const FieldValue after = (before & ~selected) | FieldValue{bits}.shift_left(Bits<Width, false>{low - begin});
      if constexpr (indexed<Field>()) {
        if (static_cast<bool>(before != after)) {
          auto &indices = static_cast<Indices &>(*this);
          std::get<Field>(indices.equalities).replace(index, before.to_uint64(), after.to_uint64());
          indices.record(index);
        }
      }
      if constexpr (widths[Field] <= 64) state_.template set<Field>(index, after.to_uint64());
      else state_.template set<Field>(index, after);
    } else if constexpr (low < high) {
      constexpr auto selected = mask(high - low) << (low - begin);
      auto bits = (value >> (low - Offset)) & mask(high - low);
      const auto before = field<Field>(index);
      const auto after = (before & ~selected) | (bits << (low - begin));
      if constexpr (indexed<Field>()) {
        if (before != after) {
          auto &indices = static_cast<Indices &>(*this);
          std::get<Field>(indices.equalities).replace(index, before, after);
          indices.record(index);
        }
      }
      state_.template set<Field>(index, after);
    }
  }
  template<unsigned Offset, unsigned FieldWidth, class Input, std::size_t... Field>
  void scatter(std::size_t index, Input value, std::index_sequence<Field...>) {
    (scatter<Offset, FieldWidth, Field>(index, value), ...);
  }
  template<class Function, class... Parameters>
  auto invoke(Function function, std::size_t index, Parameters... parameters) const {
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
  Value read(std::uint64_t index) const {
    return gather(index, Fields{});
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
    while (rank < MaxHits) consume(rank++, Value{}, false);
    return overflow;
  }
  template<unsigned Offset, unsigned FieldWidth, class Input, class Predicate, class... Parameters>
  void camWriteFiltered(const StorageModelWithLayoutImpl &current, const Mask &candidates, bool enabled,
                        Input value, Predicate predicate, Parameters... parameters) {
    if (!enabled) return;
    current.visitCandidates(candidates, [&](std::size_t i) {
      write<Offset, FieldWidth>(current.invoke(predicate, i, parameters...) != 0, i, value);
      return false;
    });
  }
  template<class Function>
  auto foreach(Function function) const {
    std::array<decltype(invoke(function, 0)), Entries> result{};
    foreachInto(function, [&](std::size_t i, auto value) { result[i] = value; });
    return result;
  }
  template<class Function, class... Parameters>
  void update(const StorageModelWithLayoutImpl &current, bool enabled, Function function, Parameters... parameters) {
    if (!enabled) return;
    for (std::size_t i = 0; i < Entries; ++i) write<0, Width>(true, i, current.invoke(function, i, parameters...));
  }
  template<class Predicate, class... Parameters>
  bool camAny(Predicate predicate, Parameters... parameters) const {
    if constexpr (StorageHasCandidates<void, Predicate, StorageModelWithLayoutImpl, Parameters...>::value)
      return camAnyFiltered(predicate.candidates(*this, parameters...), predicate, parameters...);
    for (std::size_t i = 0; i < Entries; ++i)
      if (invoke(predicate, i, parameters...) != 0) return true;
    return false;
  }
  template<class Predicate, class... Parameters>
  std::array<bool, Entries> camHitVec(Predicate predicate, Parameters... parameters) const {
    std::array<bool, Entries> result{};
    if constexpr (StorageHasCandidates<void, Predicate, StorageModelWithLayoutImpl, Parameters...>::value) {
      const auto hits = camHitMask(predicate, parameters...);
      for (std::size_t i = 0; i < Entries; ++i) result[i] = hits[i];
      return result;
    }
    for (std::size_t i = 0; i < Entries; ++i) result[i] = invoke(predicate, i, parameters...) != 0;
    return result;
  }
  template<class Predicate, class... Parameters>
  Mask camHitMask(Predicate predicate, Parameters... parameters) const {
    if constexpr (StorageHasCandidates<void, Predicate, StorageModelWithLayoutImpl, Parameters...>::value)
      return camHitMaskFiltered(predicate.candidates(*this, parameters...), predicate, parameters...);
    Mask result{};
    for (std::size_t i = 0; i < Entries; ++i)
      result[i] = invoke(predicate, i, parameters...) != 0;
    return result;
  }
  template<class Predicate, class Consumer, class... Parameters>
  void camHitIdxInto(Predicate predicate, Consumer consume, Parameters... parameters) const {
    if constexpr (StorageHasCandidates<void, Predicate, StorageModelWithLayoutImpl, Parameters...>::value)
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
    std::array<Value, MaxHits> values{};
    std::array<bool, MaxHits> hits{};
    bool overflow = false;
  };
  template<std::size_t MaxHits, class Predicate, class Consumer, class... Parameters>
  bool camReadInto(Predicate predicate, Consumer consume, Parameters... parameters) const {
    if constexpr (StorageHasCandidates<void, Predicate, StorageModelWithLayoutImpl, Parameters...>::value)
      return camReadIntoFiltered<MaxHits>(predicate.candidates(*this, parameters...), predicate, consume, parameters...);
    static_assert(MaxHits > 0 && MaxHits <= Entries, "invalid CAM hit bound");
    bool overflow = false;
    std::size_t rank = 0;
    for (std::size_t i = 0; i < Entries; ++i) {
      if (invoke(predicate, i, parameters...) == 0) continue;
      if (rank == MaxHits) { overflow = true; continue; }
      consume(rank++, read(i), true);
    }
    while (rank < MaxHits) consume(rank++, Value{}, false);
    return overflow;
  }
  template<std::size_t MaxHits, class Predicate, class... Parameters>
  Matches<MaxHits> camRead(Predicate predicate, Parameters... parameters) const {
    Matches<MaxHits> result;
    result.overflow = camReadInto<MaxHits>(predicate, [&](std::size_t rank, auto value, bool hit) {
      result.values[rank] = value; result.hits[rank] = hit;
    }, parameters...);
    return result;
  }
  template<unsigned Offset, unsigned FieldWidth, class Input, class Predicate, class... Parameters>
  void camWrite(const StorageModelWithLayoutImpl &current, bool enabled, Input value,
                Predicate predicate, Parameters... parameters) {
    if (!enabled) return;
    if constexpr (StorageHasCandidates<void, Predicate, StorageModelWithLayoutImpl, Parameters...>::value)
      return camWriteFiltered<Offset, FieldWidth>(current, predicate.candidates(current, parameters...),
        true, value, predicate, parameters...);
    for (std::size_t i = 0; i < Entries; ++i)
      write<Offset, FieldWidth>(current.invoke(predicate, i, parameters...) != 0, i, value);
  }
  template<unsigned Offset, unsigned FieldWidth, class Input>
  void write(bool enabled, std::uint64_t index, Input value) {
    static_assert(FieldWidth > 0 && Offset + FieldWidth <= Width, "invalid storage field");
    if (!enabled || index >= Entries) return;
    if constexpr (FieldWidth <= 64) {
      if constexpr (std::is_integral_v<Input>)
        scatter<Offset, FieldWidth>(static_cast<std::size_t>(index), static_cast<std::uint64_t>(value), Fields{});
      else scatter<Offset, FieldWidth>(static_cast<std::size_t>(index), Bits<FieldWidth, false>{value}.to_uint64(), Fields{});
    } else scatter<Offset, FieldWidth>(static_cast<std::size_t>(index), value, Fields{});
  }
};

template<std::size_t Entries, class IndexedFields, unsigned... FieldWidths>
using StorageModelWithIndexSet = StorageModelWithLayoutImpl<Entries, StorageFieldColumns<FieldWidths...>, IndexedFields, FieldWidths...>;
template<std::uint64_t Mask, std::size_t Count> struct StorageCheckedFieldMask : StorageFieldMask<Mask> {
  static_assert(Count >= 64 || (Mask >> (Count < 64 ? Count : 63)) == 0, "invalid indexed columns");
};
template<std::size_t Entries, std::uint64_t IndexedFields, unsigned... FieldWidths>
using StorageModelWithIndices = StorageModelWithIndexSet<Entries, StorageCheckedFieldMask<IndexedFields, sizeof...(FieldWidths)>, FieldWidths...>;
template<std::size_t Entries, class Layout, class Indices, class Widths = typename Layout::FieldWidths> struct StorageLayoutModel;
template<std::size_t Entries, class Layout, class Indices, unsigned... Widths>
struct StorageLayoutModel<Entries, Layout, Indices, std::integer_sequence<unsigned, Widths...>> {
  using Type = StorageModelWithLayoutImpl<Entries, Layout, Indices, Widths...>;
};
template<std::size_t Entries, class Layout, class Indices = StorageIndexedFieldSet<>>
using StorageModelWithLayout = typename StorageLayoutModel<Entries, Layout, Indices>::Type;
template<std::size_t Entries, unsigned... FieldWidths>
using StorageModel = StorageModelWithIndices<Entries, 0, FieldWidths...>;

} // namespace intention
