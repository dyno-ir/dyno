#pragma once

#include "dyno/CFG.h"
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

} // namespace dyno
