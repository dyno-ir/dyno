#pragma once

#include "dyno/ArenaObjStore.h"
#include "dyno/Obj.h"
#include "dynomite/IDs.h"
#include "support/ListVec.h"
#include "support/Ranges.h"
#include "support/SmallVec.h"
#include <cassert>
#include <cstdint>
#include <initializer_list>

namespace dyno {

class SATLit {
  uint32_t num;
  static constexpr uint32_t invalid = ~0u;

public:
  static constexpr SATLit fromRaw(uint32_t val) {
    SATLit lit;
    lit.num = val;
    return lit;
  }

  SATLit() = default;
  constexpr SATLit(nullref_t) : num(invalid) {}
  constexpr SATLit(ObjID varID, bool negated) : num(varID.num << 1 | negated) {}

  constexpr bool isNegated() const { return num & 1; }
  constexpr ObjID getVarID() const { return ObjID(num >> 1); }
  constexpr uint32_t raw() const { return num; }

  constexpr explicit operator bool() const { return num != invalid; }

  constexpr SATLit negated() const { return fromRaw(num ^ 1); }
  constexpr SATLit nonNegated() const { return fromRaw(num & ~1u); }
  constexpr SATLit operator-() const { return negated(); }

  friend constexpr bool operator==(SATLit a, SATLit b) {
    return a.num == b.num;
  }
  friend constexpr bool operator<(SATLit a, SATLit b) { return a.num < b.num; }
};
static_assert(sizeof(SATLit) == 4);

class SATClause : public TrailingObjArr<SATClause, SATLit> {
  friend class TrailingObjArr;
  uint32_t numLits;
  uint32_t redundant : 1;

public:
  using iterator = SATLit *;

  SATClause(ObjRef<SATClause>, size_t numLits, bool redundant = false)
      : numLits(numLits), redundant(redundant) {}

  iterator begin() { return trailing(); }
  iterator end() { return trailing() + numLits; }
  uint32_t getNumLits() const { return numLits; }
  bool isRedundant() const { return redundant; }

  SATLit &operator[](uint32_t i) {
    assert(i < numLits);
    return trailing()[i];
  }

protected:
  size_t getNumTrailing() { return numLits; }
};

class SATClauseRef : public ArenaObjRef<SATClause> {
public:
  using ArenaObjRef::ArenaObjRef;

  SATLit *begin() const { return (*this)->begin(); }
  SATLit *end() const { return (*this)->end(); }
  uint32_t getNumLits() const { return (*this)->getNumLits(); }
  SATLit &operator[](uint32_t i) const { return (**this)[i]; }
};

template <> struct ObjTraits<SATClause> {
  static constexpr DialectType ty{DMT_SAT_CLAUSE};
  using FatRefT = SATClauseRef;
};

using SATClauseStore = ArenaObjStore<SATClause>;

class SATReason {
  uint32_t tagged;
  static constexpr uint32_t invalid = ~0u;

  static constexpr SATReason fromRaw(uint32_t val) {
    SATReason reason;
    reason.tagged = val;
    return reason;
  }

public:
  SATReason() = default;
  constexpr SATReason(nullref_t) : tagged(invalid) {}

  static constexpr SATReason bin(SATLit other) {
    return fromRaw(other.raw() << 1 | 1);
  }
  static SATReason clause(ObjRef<SATClause> ref) {
    return fromRaw(ref.getObjID().num << 1);
  }

  constexpr explicit operator bool() const { return tagged != invalid; }
  constexpr bool isBin() const { return tagged & 1; }

  SATLit getBinLit() const {
    assert(isBin());
    return SATLit::fromRaw(tagged >> 1);
  }
  SATClauseRef getClause() const {
    assert(!isBin());
    return SATClauseRef{ObjRef<SATClause>{ObjID(tagged >> 1)}};
  }

  template <typename Fn> void forCauseLits(Fn fn) const {
    if (isBin()) {
      fn(getBinLit());
      return;
    }
    SATClauseRef clause = getClause();
    for (SATLit lit : Range{clause.begin() + 1, clause.end()})
      fn(lit);
  }
};

struct SATConflict {
  SATLit falseLit;
  SATReason reason;

  constexpr SATConflict(nullref_t) : falseLit(nullref), reason(nullref) {}
  constexpr SATConflict(SATLit falseLit, SATReason reason)
      : falseLit(falseLit), reason(reason) {}

  constexpr explicit operator bool() const { return bool(reason); }

  template <typename Fn> void forLits(Fn fn) const {
    if (reason.isBin()) {
      fn(falseLit);
      fn(reason.getBinLit());
      return;
    }
    SATClauseRef clause = reason.getClause();
    for (SATLit lit : clause)
      fn(lit);
  }
};

class SATWatch {
  SATLit blocker;
  uint32_t tagged;

  constexpr SATWatch(SATLit blocker, uint32_t tagged)
      : blocker(blocker), tagged(tagged) {}

public:
  static constexpr SATWatch bin(SATLit other) { return {other, 1}; }
  static SATWatch clause(SATLit blocker, ObjRef<SATClause> ref) {
    return {blocker, ref.getObjID().num << 1};
  }

  constexpr bool isBin() const { return tagged & 1; }
  constexpr SATLit getBlocker() const { return blocker; }
  SATClauseRef getClause() const {
    assert(!isBin());
    return SATClauseRef{ObjRef<SATClause>{ObjID(tagged >> 1)}};
  }
};
static_assert(sizeof(SATWatch) == 8);

enum class SATResult : uint8_t { Unknown, Sat, Unsat };

struct SATStats {
  uint64_t solves = 0;
  uint64_t decisions = 0;
  uint64_t propagations = 0;
  uint64_t conflicts = 0;
};

class SATSolver;
class SATVmtf {
public:
  using Stamp = uint32_t;
  using List = ListVec<Stamp>;
  List vars;
  Stamp stamp = 0;
  uint32_t searchPos = List::sentinel;

  void bump(SATSolver &sat, ObjID var);
  void bump(SATSolver &sat, MutArrayRef<ObjID> vars) {
    std::sort(vars.begin(), vars.end(),
              [&](ObjID a, ObjID b) { return *at(a) < *at(b); });
    for (auto var : vars) {
      bump(sat, var);
    }
  }

  SATLit getLit(uint32_t pos) { return {ObjID(pos - 1), false}; }

  SATLit decide(SATSolver &sat);

  Stamp nextStamp() {
    if (__builtin_add_overflow(stamp, 1, &stamp)) [[unlikely]] {
      stamp = 0;
      for (auto &x : Range{vars}.reverse())
        x = ++stamp;
      ++stamp;
    }
    return stamp;
  }

  List::iterator at(ObjID var) { return vars.at(var + 1); }

  void on_addVar() {
    uint32_t pos = vars.push_front(nextStamp());
    searchPos = pos;
  }

  void on_unassign(SATLit lit) {
    auto it = at(lit.getVarID());
    if (*it > vars[searchPos]) {
      searchPos = it.getPos();
    }
  }
};

class SATWatches : public TrailingObjArr<SATWatches, SATWatch> {
  friend class TrailingObjArr;
  uint32_t sz = 0;
  uint32_t cap;

public:
  using elem_type = SATWatch;
  using iterator = SATWatch *;

  SATWatches(ObjRef<SATWatches>, size_t cap) : cap(cap) {}

  iterator begin() { return trailing(); }
  iterator end() { return trailing() + sz; }
  uint32_t size() const { return sz; }
  uint32_t capacity() const { return cap; }

  void setSize(uint32_t n) {
    assert(n <= cap);
    sz = n;
  }

protected:
  size_t getNumTrailing() { return cap; }
};

class SATWatchesRef : public ArenaObjVecRef<SATWatches> {
public:
  using ArenaObjVecRef::ArenaObjVecRef;
};

template <> struct ObjTraits<SATWatches> {
  using FatRefT = SATWatchesRef;
};

using SATWatchesStore = ArenaObjStore<SATWatches>;

class SATSolver {
  friend class SATVmtf;
  SATClauseStore clauses;
  SATWatchesStore watchStore;
  uint32_t numVars = 0;

  Vec<int8_t> vals;
  Vec<SATWatchesRef> watches;
  Vec<uint32_t> levels;
  Vec<SATReason> reasons;
  Vec<uint8_t> savedNeg;
  Vec<uint8_t> seen;
  SATVmtf vmtf;

  Vec<SATLit> trail;
  Vec<uint32_t> levelStarts;
  uint32_t propHead = 0;

  Vec<SATLit> assumptions;
  Vec<SATLit> failedAssumptions;
  bool assumptionFailed = false;

  SmallVec<SATLit, 16> pendingClause;
  SmallVec<SATLit, 16> learned;

  SATResult result = SATResult::Unknown;
  bool inconsistent = false;
  SATStats stats;

  int8_t val(SATLit lit) const { return vals[lit.raw()]; }
  int8_t val(ObjID var) const { return val(SATLit{var, false}); }
  uint32_t getLevel(SATLit lit) const { return levels[lit.getVarID()]; }
  SATReason getReason(SATLit lit) const { return reasons[lit.getVarID()]; }
  uint32_t getDecisionLevel() const { return levelStarts.size(); }

  void resetIncremental();
  SATResult finish(SATResult res);
  void addPendingClause();

  void watchBin(SATLit a, SATLit b);
  SATClauseRef createClause(ArrayRef<SATLit> lits, bool redundant);

  void assign(SATLit lit, SATReason reason);
  void unassign(SATLit lit);
  void backtrack(uint32_t level);
  SATConflict propagate(SATLit falseLit);
  SATConflict propagate();

  SATLit getDecision(uint32_t level) const;
  SATLit decideAssumption();
  SATLit decide();

  void analyze(SATConflict conflict);
  void analyzeFailed(SATLit falseAssumption);
  void learn();
  void bump(MutArrayRef<ObjID> vars);

  bool checkModel();

public:
  SATLit addVar();

  template <typename It> void addClause(Range<It> lits) {
    pendingClause.clear();
    pendingClause.push_back_range(lits);
    addPendingClause();
  }

  template <typename It> void assume(Range<It> lits) {
    resetIncremental();
    assumptions.push_back_range(lits);
  }
  void assume(std::initializer_list<SATLit> lits) {
    assume(Range{lits.begin(), lits.end()});
  }

  SATResult solve();

  bool value(SATLit lit) const;
  bool isFailed(SATLit assumption) const;

  uint32_t getNumVars() const { return numVars; }
  const SATStats &getStats() const { return stats; }
};

} // namespace dyno
