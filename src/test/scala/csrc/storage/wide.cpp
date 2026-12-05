// SPDX-License-Identifier: MulanPSL-2.0
// Compile with C++17 and -include <CIRCT include>/circt/Target/CppRuntime/Bits.h.
#include "storage.hpp"
#include <cassert>
#include <random>
struct Predicate { static constexpr bool indexed(std::size_t f) { return f == 99 || f == 205; } };
template<std::size_t... F> auto model(std::index_sequence<F...>) -> intention::StorageModelWithIndexSet<
  72, intention::StorageIndexedFieldSet<Predicate>, (F == 99 ? 7 : F == 116 ? 128 : F == 205 ? 5 : 1)...>;
using Model = decltype(model(std::make_index_sequence<206>{}));
constexpr unsigned W=343, A=99, B=122, C=338;
int main() {
 Model state; std::array<std::bitset<W>,72> reference{}; std::mt19937_64 random(6);
 for(unsigned round=0;round<12;++round) {
  auto next=state; auto expected=reference;
  for(unsigned j=0;j<50;++j) {
   unsigned index=random()%74;
   const auto value=intention::Bits<128>::from_words(random(),random());
   if(j%3==0) {
    next.template write<B,128>(true,index,value);
    if(index<72) for(unsigned k=0;k<128;++k) expected[index][B+k]=(value.word(k/64)>>(k%64))&1;
   } else if(j%3==1) {
    auto v=random()%128; next.template write<A,7>(true,index,v);
    if(index<72) { for(unsigned k=0;k<7;++k) expected[index][A+k]=(v>>k)&1; }
   } else {
    next.template write<C,5>(true,index,j%32);
    if(index<72) for(unsigned k=0;k<5;++k) expected[index][C+k]=((j%32)>>k)&1;
   }
  }
  // An identity update reads committed state and overwrites earlier pending writes.
  if(round==7) { next.update(state,true,[](const auto &current,std::size_t i){return current.read(i);}); expected=reference; }
  state=next; reference=expected;
  for(unsigned i=0;i<72;++i) {
   auto value=state.read(i);
   for(unsigned k=0;k<W;++k) assert(((value.word(k/64)>>(k%64))&1)==reference[i][k]);
  }
  for(unsigned key=0;key<128;++key) {
   auto hits=state.template equal<99>(key);
   for(unsigned i=0;i<72;++i) { unsigned v=0; for(unsigned k=0;k<7;++k) v|=unsigned(reference[i][A+k])<<k; assert(hits[i]==(v==key)); }
  }
 }
 assert(!static_cast<bool>(state.read(72)));
 intention::StorageModel<4,32,32> narrow;
 narrow.template write<0,64>(true,0,-1);
 assert(narrow.read(0)==~std::uint64_t{0});
 narrow.template write<0,64>(true,0,intention::Bits<64>{17});
 assert(narrow.read(0)==17);
}
