#pragma once

#include "dyno/CFG.h"
#include "dyno/Context.h"
#include "dyno/Instr.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "dynomite/DMTContext.h"
#include "dynomite/DMTInstr.h"
#include "dynomite/SAT.h"
#include "support/SmallVec.h"

namespace dyno {

class SATSolverPass : public Pass<SATSolverPass> {
  Context &ctx;
  SATSolver solver;
  RemapObjMap<ObjMapVec<SATVar, SATLit>, 1> varLits;
  SmallVec<SATLit, 16> lits;
  SATResult lastResult = SATResult::Unknown;

  SATLit toSolverLit(SATVarRef var);
  void addClause(SATClauseDefIRef clauseDef);
  void runSAT(SATDefIRef satDef);

public:
  void reset();
  void runInstr(InstrRef instr);
  SATResult solve();
  bool value(SATVarRef var) const;
  void run();

  static constexpr auto runFuncs = mk_tuple(&SATSolverPass::run);

  explicit SATSolverPass(Context &ctx) : ctx(ctx) {}
  auto make(Context &ctx) { return SATSolverPass{ctx}; }
};

} // namespace dyno
