#pragma once

#include "dyno/CFG.h"
#include "dyno/Constant.h"
#include "dyno/Instr.h"
#include "dynomite/DMTContext.h"
#include "dynomite/IDs.h"
#include "op/IDs.h"

namespace dyno {

class SATDefIRef : public OpcodeInstrRef<InstrRef, DMT_SAT_DEF> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef body() const { return def(0); }
  BlockRef getBody() const { return body()->as<BlockRef>(); }
};

class SATVarDefIRef : public OpcodeInstrRef<InstrRef, DMT_VAR_DEF> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  auto vars() { return defs(); }
  auto getVars() { return defs().as<SATVarRef>(); }
};

class SATClauseDefIRef : public OpcodeInstrRef<InstrRef, DMT_CLAUSE_DEF> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef clause() const { return def(0); }
  SATClauseRef getClause() const { return clause()->as<SATClauseRef>(); }
};

class SATAssumeIRef : public OpcodeInstrRef<InstrRef, OP_ASSUME> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  auto lits() { return others(); }
  auto getLits() { return others().as<SATVarRef>(); }
};

class SATAssertIRef : public OpcodeInstrRef<InstrRef, OP_ASSERT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  auto lits() { return others(); }
  auto getLits() { return others().as<SATVarRef>(); }
};

class SATImpliesIRef : public OpcodeInstrRef<InstrRef, DMT_IMPLIES> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef result() const { return def(0); }
  SATVarRef getResult() const { return result()->as<SATVarRef>(); }
  OperandRef lhs() const { return other(0); }
  SATVarRef getLHS() const { return lhs()->as<SATVarRef>(); }
  OperandRef rhs() const { return other(1); }
  SATVarRef getRHS() const { return rhs()->as<SATVarRef>(); }
};

class SATCardinalityIRef : public OpcodeInstrRef<InstrRef, DMT_CARDINALITY> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef result() const { return def(0); }
  SATVarRef getResult() const { return result()->as<SATVarRef>(); }
  OperandRef count() const { return other(0); }
  uint32_t getCount() const { return count()->as<ConstantRef>().getExactVal(); }
  auto ins() { return others().drop_front(); }
  auto getIns() { return ins().as<SATVarRef>(); }
};

class SATSeqCounterIRef : public OpcodeInstrRef<InstrRef, DMT_SEQ_COUNTER> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef maxCount() const { return other(0); }
  uint32_t getMaxCount() const {
    return maxCount()->as<ConstantRef>().getExactVal();
  }
  auto ins() { return others().drop_front(); }
  auto getIns() { return ins().as<SATVarRef>(); }
  uint32_t getNumIns() const { return getNumOthers() - 1; }
  OperandRef atLeast(uint32_t count, uint32_t inCount) const {
    assert(count && count <= getMaxCount() && inCount &&
           inCount <= getNumIns());
    return def((count - 1) * getNumIns() + inCount - 1);
  }
  SATVarRef getAtLeast(uint32_t count, uint32_t ins) const {
    return atLeast(count, ins)->as<SATVarRef>();
  }
};

class SATUnaryCounterIRef : public OpcodeInstrRef<InstrRef, DMT_UNARY_COUNTER> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  uint32_t getMaxCount() const { return getNumDefs(); }
  OperandRef atLeast(uint32_t count) const {
    assert(count && count <= getMaxCount());
    return def(count - 1);
  }
  SATVarRef getAtLeast(uint32_t count) const {
    return atLeast(count)->as<SATVarRef>();
  }
};

} // namespace dyno
