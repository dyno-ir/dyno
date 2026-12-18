#include "logic/NPNLib.h"
#include <cassert>
#include <iterator>

namespace dyno {

static constexpr NPNLib::entry_t Table[] = {
#define NPNLIB_ENTRIES
#include "logic/NPNLib.inc"
#undef NPNLIB_ENTRIES
};
static_assert(std::size(Table) == NPNLib::NumEntries);

static constexpr NPNLib::canon_t Classes[] = {
#define NPNLIB_CLASSES
#include "logic/NPNLib.inc"
#undef NPNLIB_CLASSES
};
static_assert(std::size(Classes) == NPNLib::NumClasses);

TruthTable NPNLib::getCanon(unsigned classIdx) {
  assert(classIdx < NumClasses);
  return TruthTable(Classes[classIdx]).replicate(NumVars);
}

NPNLib::Match NPNLib::lookup(TruthTable tt) {
  assert(tt == tt.replicate(NumVars));
  bool outNeg = bit_select(tt.raw(), 0);
  if (outNeg)
    tt = ~tt;
  Match res = unpackEntry(Table[entryIdx(tt)]);
  res.transform.outNeg ^= outNeg;
  return res;
}

} // namespace dyno
