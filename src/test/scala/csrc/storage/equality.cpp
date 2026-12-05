// SPDX-License-Identifier: MulanPSL-2.0
// Standalone: c++ -std=c++17 -O2 -Wall -Wextra -Werror equality.cpp -o equality
#include "storage.hpp"
#include <cassert>
#include <random>

struct IndexedKey { static constexpr std::uint64_t indexed_fields = 2; };
struct OtherKey { static constexpr std::uint64_t indexed_fields = 4; };
static_assert(intention::StorageIndexedFields<IndexedKey, OtherKey, IndexedKey>::value == 6);
static_assert(intention::StorageIndexedFields<int>::value == 0);
struct WideFields {
  static constexpr bool indexed(std::size_t field) { return field == 99 || field == 205; }
};
using WideSet = intention::StorageIndexedFieldSet<IndexedKey, WideFields>;
static_assert(WideSet::contains<1>() && WideSet::contains<99>() && WideSet::contains<205>());
static_assert(!WideSet::contains<64>() && !WideSet::contains<206>());
static_assert(!std::is_copy_constructible_v<intention::StorageEqualityIndex<65>>);
using Unindexed = intention::StorageModel<65, 16, 16, 1>;
static_assert(sizeof(Unindexed) == sizeof(Unindexed::State));

struct EqualPredicate {
  std::size_t *evaluations;
  template<class State> auto candidates(const State &state, std::uint64_t key) const {
    return state.template equal<1>(key) & state.template column<0>();
  }
  template<class State>
  bool operator()(const State &state, std::size_t i, std::uint64_t) const {
    ++*evaluations;
    return state.template field<2>(i) < 3;
  }
};

template<std::size_t N> void checkStorage() {
  using Model = intention::StorageModelWithIndices<N, 6, 1, 8, 7>;
  Model state;
  std::array<std::uint64_t, N> reference{};
  std::mt19937_64 random(N);
  const auto verify = [&] {
    for (unsigned key = 0; key < 256; ++key) {
      typename Model::Mask expected;
      for (std::size_t i = 0; i < N; ++i)
        expected[i] = ((reference[i] >> 1) & 255) == key;
      assert(state.template equal<1>(key) == expected);
    }
    assert(state.template equal<1>(256).none());
    assert(state.template equal<0>(2).none());
    assert(state.template equal<0>(0) == ~state.template column<0>());
    assert(state.template equal<0>(1) == state.template column<0>());
    for (std::size_t i = 0; i < N; ++i) assert(state.read(i) == reference[i]);
  };
  verify(); // Reset state, including every implicit zero entry.
  for (unsigned round = 0; round < 12; ++round) {
    auto next = state;
    for (unsigned j = 0; j < 150; ++j) {
      auto index = random() % (N + 2), value = random();
      const bool enabled = j % 7 != 0;
      switch (j % 3) {
      case 0:
        next.template write<0, 16>(enabled, index, value);
        if (enabled && index < N) reference[index] = value & 65535;
        break;
      case 1: // Crosses the bit, key and payload columns.
        next.template write<0, 12>(enabled, index, value);
        if (enabled && index < N)
          reference[index] = (reference[index] & ~std::uint64_t{4095}) | (value & 4095);
        break;
      default: // Partially replaces the indexed field, with duplicate keys.
        next.template write<3, 3>(enabled, index, value);
        if (enabled && index < N)
          reference[index] = (reference[index] & ~std::uint64_t{56}) | ((value & 7) << 3);
      }
    }
    // Repeated writes move an entry out of a bucket and back into zero.
    next.template write<1, 8>(true, 0, 17);
    next.template write<1, 8>(true, 0, 17);
    next.template write<1, 8>(true, 0, 0);
    reference[0] &= ~std::uint64_t{510};
    state = next;
    verify();
  }
  const auto full = [](const auto &current, std::size_t i, std::uint64_t key) {
    const auto entry = current.read(i);
    return (entry & 1) && ((entry >> 1) & 255) == key && (entry >> 9) < 3;
  };
  for (unsigned key = 0; key < 256; ++key) {
    std::size_t evaluations = 0;
    EqualPredicate predicate{&evaluations};
    const auto candidates = predicate.candidates(state, key);
    assert(state.camHitMask(predicate, key) == state.camHitMask(full, key));
    assert(evaluations == candidates.count());
    assert(state.camAny(predicate, key) == state.camAny(full, key));
    assert(state.camHitVec(predicate, key) == state.camHitVec(full, key));
    assert(state.camHitIdx(predicate, key) == state.camHitIdx(full, key));
    const auto actual = state.template camRead<1>(predicate, key);
    const auto expected = state.template camRead<1>(full, key);
    assert(actual.values == expected.values && actual.hits == expected.hits &&
           actual.overflow == expected.overflow);
    auto next = state;
    next.template camWrite<1, 8>(state, true, 0, predicate, key);
    const auto hits = state.camHitMask(full, key);
    for (std::size_t i = 0; i < N; ++i)
      assert(next.read(i) == (hits[i] ? state.read(i) & ~std::uint64_t{510} : state.read(i)));
    assert(next.template equal<1>(0) == (state.template equal<1>(0) | hits));
    // The predicate always observes the committed state, even after an earlier write.
    if (key != 0) {
      next.template write<1, 8>(true, 0, key);
      next.template camWrite<1, 8>(state, true, 0, predicate, key);
      assert(next.template field<1>(0) == (hits[0] ? 0 : key));
    }
  }
  auto cleared = state;
  cleared.update(state, true, [](const auto &, std::size_t) { return 0; });
  assert(cleared.template equal<1>(0).all());
  assert(cleared.template equal<2>(0).all());
  assert(cleared.template equal<1>(17).none());
}

template<unsigned Width> void checkWidth() {
  intention::StorageModelWithIndices<65, Width == 1 ? 0 : 1, Width> state;
  constexpr auto maximum = intention::mask(Width);
  state.template write<0, Width>(true, 0, maximum);
  state.template write<0, Width>(true, 64, maximum);
  const auto hits = state.template equal<0>(maximum);
  assert(hits.count() == 2 && hits[0] && hits[64]);
  state.template write<0, Width>(true, 0, 0);
  assert(state.template equal<0>(maximum).count() == 1);
  assert(state.template equal<0>(0).count() == 64);
  auto copy = state;
  copy.template write<0, Width>(true, 64, 0);
  assert(copy.template equal<0>(maximum).none());
  assert(state.template equal<0>(maximum).count() == 1);
}

template<std::size_t N> void checkCycleSynchronization() {
  using Model = intention::StorageModelWithIndices<N, 1, 8, 16>;
  std::array<Model, 2> storage;
  std::array<std::uint64_t, N> reference{};
  std::mt19937_64 random(N);
  for (unsigned cycle = 0; cycle < 600; ++cycle) {
    auto &current = storage[cycle % 2];
    auto &next = storage[(cycle + 1) % 2];
    const auto check = [&](const auto &state, const auto &values) {
      for (unsigned key = 0; key <= 16; ++key) {
        typename Model::Mask expected;
        for (std::size_t i = 0; i < N; ++i) expected[i] = (values[i] & 255) == key;
        assert(state.template equal<0>(key) == expected);
      }
      for (std::size_t i = 0; i < N; ++i) assert(state.read(i) == values[i]);
    };
    check(current, reference);
    next = current;
    auto updated = reference;
    for (unsigned j = 0; j < 4; ++j) {
      const auto i = random() % N;
      const auto key = random() % 17;
      next.template write<0, 8>(true, i, key);
      updated[i] = (updated[i] & ~std::uint64_t{255}) | key;
      // A changed key can return to its base value in the same cycle.
      if (j == 1) {
        next.template write<0, 8>(true, i, reference[i]);
        updated[i] = reference[i];
      }
      const auto payload = random() & 65535;
      next.template write<8, 16>(true, i, payload);
      updated[i] = (updated[i] & 255) | (payload << 8);
    }
    if (cycle % 31 == 0) {
      next.update(current, true, [](const auto &, std::size_t) { return 0; });
      updated.fill(0);
    }
    check(current, reference);
    check(next, updated);
    if (cycle % 17 == 0) {
      // Independent snapshots and overwriting an unrelated destination must
      // use the general reconciliation path, not an unrelated delta journal.
      Model snapshot = current;
      snapshot = next;
      const auto *same = &snapshot;
      snapshot = *same;
      check(snapshot, updated);
      snapshot = current;
      check(snapshot, reference);
    }
    reference = updated;
  }
}

int main() {
  checkStorage<1>();
  checkStorage<63>();
  checkStorage<64>();
  checkStorage<65>();
  checkStorage<129>();
  checkStorage<4097>();
  checkWidth<1>();
  checkWidth<2>();
  checkWidth<8>();
  checkWidth<16>();
  checkWidth<32>();
  checkWidth<63>();
  checkWidth<64>();
  checkCycleSynchronization<1>();
  checkCycleSynchronization<65>();
  checkCycleSynchronization<129>();
}
