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

  SATLit toSolverLit(SATVarRef var);
  void addClause(SATClauseDefIRef clauseDef);
  void runSAT(SATDefIRef satDef);

public:
  void run();

  static constexpr auto runFuncs = mk_tuple(&SATSolverPass::run);

  explicit SATSolverPass(Context &ctx) : ctx(ctx) {}
  auto make(Context &ctx) { return SATSolverPass{ctx}; }
};

} // namespace dyno
