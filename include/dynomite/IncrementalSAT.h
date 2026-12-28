#pragma once

#include "dyno/CFG.h"
#include "dyno/Context.h"
#include "dynomite/DMTBuilder.h"
#include "dynomite/DMTInstr.h"
#include "dynomite/passes/LowerTseitin.h"
#include "dynomite/passes/SATSolver.h"

namespace dyno {

class IncrementalSAT {
  Context &ctx;
  LowerTseitinPass tseitin;
  SATSolverPass solver;
  SATDefIRef satDef{nullref};
  InstrRef last{nullref};

  Range<BlockRef::iterator> pending() {
    BlockRef body = satDef.getBody();
    return Range{last ? std::next(BlockRef::iterator{ctx.getCFG()[last]})
                      : body.begin(),
                 body.end()};
  }

public:
  void begin(DMTBuilder &build, InstrRef insertPoint) {
    solver.reset();
    build.setInsertIt(insertPoint);
    satDef = build.buildSATDef();
    build.setInsertIt(satDef.getBody());
    last = satDef.getBody().getTerminator();
  }

  SATResult solve() {
    tseitin.lowerRange(pending());
    for (InstrRef instr : pending())
      solver.runInstr(instr);
    last = satDef.getBody().getTerminator();
    return solver.solve();
  }

  bool value(SATVarRef var) const { return solver.value(var); }

  void end() {
    ctx.destroyInstr(satDef);
    satDef = SATDefIRef{nullref};
  }

  explicit IncrementalSAT(Context &ctx) : ctx(ctx), tseitin(ctx), solver(ctx) {}
};

} // namespace dyno
