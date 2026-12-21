#include "dynomite/SAT.h"
#include <algorithm>
#include <cassert>
#include <cstdint>

namespace dyno {

SATLit SATSolver::addVar() {
  resetIncremental();
  ObjID var{numVars++};
  vals.resize(2 * numVars, 0);
  watches.resize(2 * numVars);
  levels.resize(numVars, 0);
  reasons.resize(numVars, SATReason{nullref});
  savedNeg.resize(numVars, 1);
  seen.resize(numVars, 0);
  vmtf.on_addVar();
  return SATLit{var, false};
}

void SATSolver::resetIncremental() {
  backtrack(0);
  result = SATResult::Unknown;
  failedAssumptions.clear();
  assumptionFailed = false;
}

SATResult SATSolver::finish(SATResult res) {
  assumptions.clear();
  result = res;
  return result;
}

void SATSolver::addPendingClause() {
  auto scope = clauses.bind();
  resetIncremental();
  if (inconsistent)
    return;

  std::sort(pendingClause.begin(), pendingClause.end());
  SATLit *uniqueEnd = std::unique(pendingClause.begin(), pendingClause.end());
  pendingClause.downsize(uniqueEnd - pendingClause.begin());

  uint32_t numKept = 0;
  for (uint32_t i = 0; i < pendingClause.size(); ++i) {
    SATLit lit = pendingClause[i];
    assert(lit.getVarID() < numVars && "SATLit of unknown variable");
    if (i + 1 < pendingClause.size() && pendingClause[i + 1] == -lit)
      return;
    int8_t litVal = val(lit);
    if (litVal > 0)
      return;
    if (litVal < 0)
      continue;
    pendingClause[numKept++] = lit;
  }
  pendingClause.downsize(numKept);

  switch (pendingClause.size()) {
  case 0:
    inconsistent = true;
    return;
  case 1:
    assign(pendingClause[0], nullref);
    return;
  case 2:
    watchBin(pendingClause[0], pendingClause[1]);
    return;
  default:
    createClause(pendingClause, false);
    return;
  }
}

void SATSolver::watchBin(SATLit a, SATLit b) {
  watches[a.raw()].push_back(SATWatch::bin(b));
  watches[b.raw()].push_back(SATWatch::bin(a));
}

SATClauseRef SATSolver::createClause(ArrayRef<SATLit> lits, bool redundant) {
  SATClauseRef clause = clauses.create(lits.size(), redundant);
  std::copy(lits.begin(), lits.end(), clause.begin());
  watches[clause[0].raw()].push_back(SATWatch::clause(clause[1], clause));
  watches[clause[1].raw()].push_back(SATWatch::clause(clause[0], clause));
  return clause;
}

void SATSolver::assign(SATLit lit, SATReason reason) {
  assert(!val(lit) && "SATLit already assigned");
  vals[lit.raw()] = 1;
  vals[lit.negated().raw()] = -1;
  uint32_t var = lit.getVarID();
  levels[var] = getDecisionLevel();
  reasons[var] = reason;
  trail.push_back(lit);
}

void SATSolver::unassign(SATLit lit) {
  vals[lit.raw()] = 0;
  vals[lit.negated().raw()] = 0;
  uint32_t var = lit.getVarID();
  savedNeg[var] = lit.isNegated();
  vmtf.on_unassign(lit);
}

void SATSolver::backtrack(uint32_t level) {
  if (level >= getDecisionLevel())
    return;
  uint32_t start = levelStarts[level];
  for (SATLit lit : Range{trail.begin() + start, trail.end()})
    unassign(lit);
  trail.downsize(start);
  levelStarts.downsize(level);
  propHead = start;
}

SATConflict SATSolver::propagate(SATLit propLit) {
  SATLit falseLit = -propLit;
  SATWatches &ws = watches[falseLit.raw()];
  SATWatch *in = ws.begin();
  SATWatch *out = ws.begin();
  SATWatch *end = ws.end();
  SATConflict conflict = nullref;
  while (in != end && !conflict) {
    SATWatch watch = *in++;
    SATLit blocker = watch.getBlocker();
    int8_t blockerVal = val(blocker);
    // fast-path: clause is true
    if (blockerVal > 0) {
      *out++ = watch;
      continue;
    }
    if (watch.isBin()) {
      *out++ = watch;
      if (blockerVal < 0)
        conflict = {falseLit, SATReason::bin(blocker)};
      else
        assign(blocker, SATReason::bin(falseLit));
      continue;
    }
    SATClauseRef clauseRef = watch.getClause();
    SATClause &clause = *clauseRef;
    if (clause[0] == falseLit)
      std::swap(clause[0], clause[1]);
    SATLit other = clause[0];
    int8_t otherVal = val(other);
    if (otherVal > 0) {
      *out++ = SATWatch::clause(other, clauseRef);
      continue;
    }
    SATLit *replacement =
        std::find_if(clause.begin() + 2, clause.end(),
                     [&](SATLit lit) { return val(lit) >= 0; });
    if (replacement == clause.end()) {
      *out++ = SATWatch::clause(other, clauseRef);
      if (otherVal < 0)
        conflict = {falseLit, SATReason::clause(clauseRef)};
      else
        assign(other, SATReason::clause(clauseRef));
      continue;
    }
    if (val(*replacement) > 0) {
      *out++ = SATWatch::clause(*replacement, clauseRef);
      continue;
    }
    std::swap(clause[1], *replacement);
    watches[clause[1].raw()].push_back(SATWatch::clause(other, clauseRef));
  }
  out = std::copy(in, end, out);
  ws.downsize(out - ws.begin());
  return conflict;
}

SATConflict SATSolver::propagate() {
  for (; propHead < trail.size(); ++propHead) {
    ++stats.propagations;
    if (SATConflict conflict = propagate(trail[propHead]))
      return conflict;
  }
  return nullref;
}

SATLit SATSolver::getDecision(uint32_t level) const {
  uint32_t start = levelStarts[level - 1];
  if (start == trail.size())
    return nullref;
  SATLit lit = trail[start];
  // FIXME: assert?
  if (levels[lit.getVarID()] != level)
    return nullref;
  assert(!reasons[lit.getVarID()] && "first SATLit of a level must be decided");
  return lit;
}

SATLit SATSolver::decideAssumption() {
  for (; getDecisionLevel() < assumptions.size();
       levelStarts.push_back(trail.size())) {
    SATLit lit = assumptions[getDecisionLevel()];
    int8_t litVal = val(lit);
    if (litVal < 0) {
      analyzeFailed(lit);
      return nullref;
    }
    if (litVal == 0)
      return lit;
  }
  return nullref;
}

SATLit SATSolver::decide() {
  SATLit lit = vmtf.decide(*this);
  if (!lit)
    return nullref;
  return SATLit{lit.getVarID(), bool(savedNeg[lit.getVarID()])};
}

SATLit SATVmtf::decide(SATSolver &sat) {
  for (auto it = vars.at(searchPos), end = vars.end(); it != end; ++it) {
    SATLit lit = getLit(it.getPos());
    if (sat.val(lit))
      continue;
    searchPos = it.getPos();
    return lit;
  }
  return nullref;
}

void SATSolver::analyze(SATConflict conflict) {
  learned.clear();
  SmallVec<ObjID, 16> bumps;
  uint32_t curLevel = getDecisionLevel();
  uint32_t countCurLevel = 0;
  // Conflict on level 0 -> formula inconsistent
  if (curLevel == 0)
    return;
  // Goal: Find the UIP and force it false under the currently active decisions.
  // Resolve (aka reverse apply) the implications modeled by the propagated
  // clauses backwards until only one literal on the current decision level
  // remains in our conflict (this lit is the UIP). This means when we
  // backtrack to the second highest level in the conflict clause, we now get
  // immediate propgation, because the UIP is forced. Profit!
  // Example trail: a | b | c d e
  // conflict: -a -c -e
  // reasons: -c d, -d e (read as d -> e, and reverse substitute)
  // resolved clause we learned: -a -d
  learned.push_back(nullref); // placeholder for UIP
  // We can do this by just walking backward over the trail and looking at the
  // literals from the conflict clause, which gives us a topological order of
  // which implications we need to reverse. Do this until we only have one
  // literal remaining from the current level (countCurLevel).
  // Important invariants:
  // - All lits in conflict clause are assigned false.
  // - All lits in reason clauses are assigned false except the forced true lit.
  // - All lits on trail are assigned true and each lit only appears once the
  // trail.
  // We can just throw the vars together into a seen set that serves two
  // purposes:
  // - Dedupe the lower level literals we find that we must put in the learned
  // clause.
  // - Act as a parity bit of how often we have seen a variable. E.g. we see -a
  //   in the conflict clause, then we see a on the trail, due to the invariants
  //   above, we know they cancel out, even though we aren't tracking the
  //   polarity in the seen set.
  auto insert = [&](SATLit lit) {
    uint32_t litLevel = getLevel(lit);
    if (litLevel == 0)
      return;
    ObjID var = lit.getVarID();
    if (seen[var])
      return;
    seen[lit.getVarID()] = 1;
    bumps.push_back(var);
    if (litLevel == curLevel) {
      ++countCurLevel;
      return;
    }
    learned.push_back(lit);
  };
  conflict.forLits(insert);

  for (uint32_t i = trail.size(); i-- > levelStarts[0];) {
    SATLit lit = trail[i];
    ObjID var = lit.getVarID();
    if (!seen[var])
      continue;
    if (countCurLevel <= 1) {
      learned[0] = -lit;
      break;
    }
    SATReason reason = getReason(lit);
    assert(reason);
    reason.forCauseLits(insert);
    seen[var] = 0;
    --countCurLevel;
  }
  for (auto lit : learned)
    seen[lit.getVarID()] = 0;
  bump(bumps);
  if (learned.size() < 2)
    return;
  // learned[0] = UIP
  // learned[1] = max level learned literal (the backtrack target)
  auto it = std::max_element(
      learned.begin() + 1, learned.end(),
      [&](SATLit a, SATLit b) { return getLevel(a) < getLevel(b); });
  std::swap(learned[1], *it);
}

void SATSolver::bump(MutArrayRef<ObjID> vars) { vmtf.bump(*this, vars); }

void SATVmtf::bump(SATSolver &sat, ObjID var) {
  auto it = at(var);
  uint32_t pos = it.getPos();
  if (it.isFront())
    return;
  *it = nextStamp();
  auto next = it.getNext();
  it.moveToFront();
  if (!sat.val(var))
    searchPos = pos;
  else if (pos == searchPos)
    searchPos = next.getPos();
}

void SATSolver::analyzeFailed(SATLit falseAssumption) {
  assumptionFailed = true;
  failedAssumptions.push_back(falseAssumption);
  uint32_t var = falseAssumption.getVarID();
  if (levels[var] == 0)
    return;
  seen[var] = 1;
  for (uint32_t i = trail.size(); i-- > levelStarts[0];) {
    SATLit lit = trail[i];
    uint32_t litVar = lit.getVarID();
    if (!seen[litVar])
      continue;
    seen[litVar] = 0;
    SATReason reason = reasons[litVar];
    if (!reason) {
      failedAssumptions.push_back(lit);
      continue;
    }
    reason.forCauseLits([&](SATLit reasonLit) {
      uint32_t reasonVar = reasonLit.getVarID();
      if (levels[reasonVar] > 0)
        seen[reasonVar] = 1;
    });
  }
}

void SATSolver::learn() {
  SATLit uip = learned[0];
  switch (learned.size()) {
  case 1:
    assign(uip, nullref);
    return;
  case 2:
    watchBin(learned[0], learned[1]);
    assign(uip, SATReason::bin(learned[1]));
    return;
  default: {
    SATClauseRef clause = createClause(learned, true);
    assign(uip, SATReason::clause(clause));
    return;
  }
  }
}

SATResult SATSolver::solve() {
  auto scope = clauses.bind();
  ++stats.solves;
  resetIncremental();
  if (inconsistent)
    return finish(SATResult::Unsat);

  for (;;) {
    if (SATConflict conflict = propagate()) {
      ++stats.conflicts;
      analyze(conflict);
      if (learned.empty()) {
        inconsistent = true;
        return finish(SATResult::Unsat);
      }
      backtrack(learned.size() < 2 ? 0 : getLevel(learned[1]));
      learn();
      continue;
    }

    SATLit decision = decideAssumption();
    if (assumptionFailed)
      return finish(SATResult::Unsat);
    if (!decision)
      decision = decide();
    if (!decision) {
      assert(checkModel());
      return finish(SATResult::Sat);
    }
    ++stats.decisions;
    levelStarts.push_back(trail.size());
    assign(decision, nullref);
  }
}

bool SATSolver::checkModel() {
  for (SATClauseRef clause : clauses)
    if (std::none_of(clause.begin(), clause.end(),
                     [&](SATLit lit) { return val(lit) > 0; }))
      return false;
  for (uint32_t raw = 0; raw < 2 * numVars; ++raw) {
    SATLit lit = SATLit::fromRaw(raw);
    for (SATWatch watch : watches[raw])
      if (watch.isBin() && val(lit) <= 0 && val(watch.getBlocker()) <= 0)
        return false;
  }
  return true;
}

bool SATSolver::value(SATLit lit) const {
  assert(result == SATResult::Sat);
  return val(lit) > 0;
}

bool SATSolver::isFailed(SATLit assumption) const {
  assert(result == SATResult::Unsat);
  return std::find(failedAssumptions.begin(), failedAssumptions.end(),
                   assumption) != failedAssumptions.end();
}

void SATSolver::dump() {
  auto scope = clauses.bind();
  auto dumpLit = [](SATLit lit) {
    dbgs() << (lit.isNegated() ? "-" : "") << lit.getVarID().num + 1;
  };
  auto dumpLits = [&](auto lits) {
    dbgs() << "{";
    for (auto [i, lit] : lits.enumerate()) {
      if (i != 0)
        dbgs() << ", ";
      dumpLit(lit);
    }
    dbgs() << "}\n";
  };
  dbgs() << "Clauses:\n";
  for (uint32_t raw = 0; raw < 2 * numVars; ++raw) {
    SATLit lit = SATLit::fromRaw(raw);
    for (SATWatch watch : watches[raw]) {
      if (!watch.isBin() || watch.getBlocker() < lit)
        continue;
      SATLit binLits[] = {lit, watch.getBlocker()};
      dumpLits(Range{std::begin(binLits), std::end(binLits)});
    }
  }
  for (SATClauseRef clause : clauses)
    dumpLits(Range{clause.begin(), clause.end()});
}

} // namespace dyno
