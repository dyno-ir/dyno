#include "dynomite/passes/SATSolver.h"
#include "dynomite/passes/LowerTseitin.h"
#include "support/ErrorRecovery.h"

namespace dyno {

template <>
void registerDialectPasses<DIALECT_DYNOMITE>(PassRegistry &passRegistry) {
  passRegistry.registerPass<SATSolverPass>(DIALECT_DYNOMITE);
  passRegistry.registerPass<LowerTseitinPass>(DIALECT_DYNOMITE);
}

SATLit SATSolverPass::toSolverLit(SATVarRef var) {
  SATLit lit = varLits[var];
  return var.isNegated() ? -lit : lit;
}

void SATSolverPass::addClause(SATClauseDefIRef clauseDef) {
  lits.clear();
  {
    auto &store = ctx.getStore<SATClause>();
    auto scope = store.bind();
    for (SATLit lit : clauseDef.getClause())
      lits.push_back(toSolverLit(SATVarRef{lit}));
  }
  solver.addClause(Range{lits.begin(), lits.end()});
}

void SATSolverPass::runSAT(SATDefIRef satDef) {
  solver = SATSolver{};
  varLits.clear();
  SATResult lastResult = SATResult::Unknown;

  for (InstrRef instr : satDef.getBody()) {
    switch (*instr.getDialectOpcode()) {
    case *DMT_VAR_DEF:
      lastResult = SATResult::Unknown;
      for (SATVarRef var : SATVarDefIRef{instr}.getVars())
        varLits.get_ensure(var) = solver.addVar();
      break;
    case *DMT_CLAUSE_DEF:
      lastResult = SATResult::Unknown;
      addClause(instr);
      break;
    case *OP_ASSUME:
      lastResult = SATResult::Unknown;
      lits.clear();
      for (SATVarRef var : SATAssumeIRef{instr}.getLits())
        lits.push_back(toSolverLit(var));
      solver.assume(Range{lits.begin(), lits.end()});
      break;
    case *DMT_ASSERT_SAT:
    case *DMT_ASSERT_UNSAT: {
      lastResult = solver.solve();
      SATResult expected =
          instr.isOpc(DMT_ASSERT_SAT) ? SATResult::Sat : SATResult::Unsat;
      if (lastResult != expected)
        report_fatal_error(ctx, instr,
                           lastResult == SATResult::Sat ? "result is sat"
                                                        : "result is unsat");
      break;
    }
    case *OP_ASSERT: {
      if (lastResult != SATResult::Sat)
        report_fatal_error(ctx, instr,
                           "op.ASSERT requires a preceding SAT result");
      for (SATVarRef var : SATAssertIRef{instr}.getLits())
        if (!solver.value(toSolverLit(var)))
          report_fatal_error(ctx, instr, "literal is false in assignment");
      break;
    }
    default:
      report_fatal_error(ctx, instr, "unsupported instr");
    }
  }
}

void SATSolverPass::run() {
  for (InstrRef instr : ctx.getCtx<DMTDialectContext>().problems)
    if (auto satDef = instr.dyn_as<SATDefIRef>())
      runSAT(satDef);
}

} // namespace dyno
