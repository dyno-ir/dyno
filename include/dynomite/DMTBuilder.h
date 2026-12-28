#pragma once

#include "dyno/Builder.h"
#include "dynomite/DMTContext.h"
#include "dynomite/DMTInstr.h"
#include "support/ArrayRef.h"
#include <algorithm>

namespace dyno {

class DMTBuilder : public CoreBuilder {
public:
  using CoreBuilder::CoreBuilder;

  SATClauseRef createClause(ArrayRef<SATLit> lits) {
    auto &store = ctx.getStore<SATClause>();
    auto scope = store.bind();
    SATClauseRef clause = store.create(lits.size());
    std::copy(lits.begin(), lits.end(), clause.begin());
    return clause;
  }

  SATClauseDefIRef buildClauseDef(ArrayRef<SATLit> lits) {
    auto scope = ctx.getStore<SATClause>().bind();
    return buildInstrRaw(DMT_CLAUSE_DEF,
                         ArrayRef<FatDynObjRef<>>{createClause(lits)})
        .instr();
  }

  SATVarDefIRef buildVarDef(ArrayRef<SATVarRef> vars) {
    return buildInstrRaw(DMT_VAR_DEF, vars).instr();
  }

  SATVarDefIRef buildVars(SmallVecImpl<SATVarRef> &vars, uint32_t num) {
    size_t base = vars.size();
    for (uint32_t i = 0; i < num; ++i)
      vars.push_back(ctx.getStore<SATVar>().create());
    return buildVarDef(ArrayRef<SATVarRef>{vars.begin() + base, vars.end()});
  }

  SATVarRef buildVar() {
    SATVarRef var = ctx.getStore<SATVar>().create();
    buildVarDef({var});
    return var;
  }

  SATDefIRef buildSATDef() {
    return buildInstrRaw(DMT_SAT_DEF,
                         ArrayRef<FatDynObjRef<>>{cfg.createBlock()})
        .instr();
  }

  SATVarRef buildGate(DialectOpcode opc, ArrayRef<SATVarRef> ins) {
    SATVarRef gate = ctx.getStore<SATVar>().create();
    buildInstrRaw(opc, ArrayRef<SATVarRef>{gate}, ins);
    return gate;
  }

  SATSeqCounterIRef buildSeqCounter(uint32_t maxCount,
                                    ArrayRef<SATVarRef> ins) {
    SmallVec<SATVarRef, 32> outs;
    for (size_t i = 0; i < maxCount * ins.size(); ++i)
      outs.push_back(ctx.getStore<SATVar>().create());
    return buildInstrRaw(
               DMT_SEQ_COUNTER, ArrayRef<SATVarRef>{outs},
               ArrayRef<FatDynObjRef<>>{ConstantRef{32, maxCount, 0, 0}},
               ins.size())
        .addRefs(ins)
        .instr();
  }

  SATUnaryCounterIRef buildUnaryCounter(SmallVecImpl<SATVarRef> &atLeast,
                                        uint32_t maxCount) {
    size_t base = atLeast.size();
    for (uint32_t i = 0; i < maxCount; ++i)
      atLeast.push_back(ctx.getStore<SATVar>().create());
    return buildInstrRaw(
               DMT_UNARY_COUNTER,
               ArrayRef<SATVarRef>{atLeast.begin() + base, atLeast.end()},
               ArrayRef<SATVarRef>{})
        .instr();
  }

  SATAssumeIRef buildAssume(ArrayRef<SATVarRef> lits) {
    return buildInstrRaw(OP_ASSUME, ArrayRef<FatDynObjRef<>>{}, lits).instr();
  }

  InstrRef buildAssertUnsat() {
    return buildInstrRaw(DMT_ASSERT_UNSAT, 0).instr();
  }

  SATVarRef buildMovedVarDef(OperandRef def) {
    auto var = def->as<SATVarRef>();
    def.replace(FatDynObjRef<>{nullref});
    buildVarDef({var});
    return var;
  }
};

} // namespace dyno
