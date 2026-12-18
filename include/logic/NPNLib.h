#pragma once

#include "support/Bits.h"
#include "support/TruthTable.h"
#include <bit>
#include <cassert>
#include <cstddef>
#include <cstdint>

namespace dyno {

class NPNLib {
public:
  using entry_t = uint32_t;
  using canon_t = uint16_t;
  static constexpr unsigned NumVars = 4;
  static constexpr unsigned NumClasses = 222;
  static constexpr unsigned ClassBits = std::bit_width(NumClasses - 1);
  static constexpr size_t NumEntries =
      bit_mask<size_t>(TruthTable::size(NumVars) - 1);
  static_assert(TruthTable::size(NumVars) <= bit_mask_sz<canon_t>);

  struct Match {
    NPNTransform transform;
    unsigned classIdx;

    [[gnu::always_inline]] constexpr BitIO<entry_t> map(BitIO<entry_t> io) {
      io.map(classIdx, ClassBits);
      return transform.map(io, NumVars);
    }

    TruthTable getCanon() const { return NPNLib::getCanon(classIdx); }
  };

  [[gnu::always_inline]] static constexpr size_t entryIdx(TruthTable tt) {
    assert(!bit_select(tt.raw(), 0));
    return tt.raw(NumVars) >> 1;
  }

  [[gnu::always_inline]] static constexpr entry_t packEntry(Match match) {
    assert(match.classIdx < NumClasses);
    entry_t entry;
    match.map(BitIO<entry_t>::writer(entry));
    return entry;
  }

  [[gnu::always_inline]] static constexpr Match unpackEntry(entry_t entry) {
    Match res;
    res.map(BitIO<entry_t>::reader(entry));
    return res;
  }

  static TruthTable getCanon(unsigned classIdx);
  static Match lookup(TruthTable tt);
};

} // namespace dyno
