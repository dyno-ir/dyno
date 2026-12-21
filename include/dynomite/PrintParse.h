#pragma once

#include "dyno/InstrPrinter.h"
#include "dyno/Parser.h"
#include "dynomite/DMTBuilder.h"
#include "dynomite/DMTContext.h"
#include "dynomite/IDs.h"
#include "support/Result.h"

namespace dyno {

class DMTDialectPrinter {
  PrinterBase *base;

public:
  static constexpr DialectID dialect{DIALECT_DYNOMITE};

  DMTDialectPrinter(PrinterBase *base) : base(base) {
    base->interfaces.registerVal<PrinterBase::type::print_fn>(
        dialect,
        CallableRef{this, BindMethod<&DMTDialectPrinter::printType>::fv});
    base->interfaces.registerVal<PrinterBase::name_fn>(
        dialect,
        CallableRef{this, BindMethod<&DMTDialectPrinter::getName>::fv});
  }

  std::optional<IntroducedName> getName(FatDynObjRef<> ref) {
    switch (ref.getTyID()) {
    case DMT_SAT_VAR.type:
      return IntroducedName{ref.as<SATVarRef>().getLit().getVarID(),
                            std::to_array("v\0\0")};
    default:
      return std::nullopt;
    }
  }

  bool printType(FatDynObjRef<> ref, bool didIntroduce) {
    switch (ref.getTyID()) {
    case DMT_SAT_VAR.type: {
      SATVarRef var = ref.as<SATVarRef>();
      if (didIntroduce)
        return false;
      if (!var.isNegated()) {
        base->printRefOrUse(var, true);
        return true;
      }
      base->printTypeDefault(DMT_INV);
      base->str << "(";
      base->printRefOrUse(var.nonNegated(), true);
      base->str << ")";
      return true;
    }
    case DMT_SAT_CLAUSE.type: {
      if (!base->ctx)
        return false;
      auto &store = base->ctx->getStore<SATClause>();
      auto scope = store.bind();
      SATClauseRef clause = ref.as<SATClauseRef>();
      base->printTypeDefault(ref);
      base->str << "(";
      for (auto [i, lit] : Range{clause.begin(), clause.end()}.enumerate()) {
        if (i != 0)
          base->str << ", ";
        base->printRefOrUse(SATVarRef{lit});
      }
      base->str << ")";
      return true;
    }
    default:
      return false;
    }
  }
};

class DMTDialectParser {
  ParserBase *base;

  Result<SATVarRef, ParseError> parseLit() {
    DYNO_EXPECT(ref, base->parseUseOperand());
    auto var = ref.dyn_as<SATVarRef>();
    if (!var)
      return base->lexer->makeErrorOnPeekToken("expected dmt.satvar operand");
    return var;
  }

public:
  static constexpr DialectID dialect{DIALECT_DYNOMITE};

  explicit DMTDialectParser(ParserBase *base) : base(base) {
    base->interfaces.registerVal<ParserBase::obj_parse_fn>(
        dialect,
        CallableRef{this, BindMethod<&DMTDialectParser::parseObj>::fv});
  }

  Result<FatDynObjRef<>, ParseError> parseObj(DialectType type, ArrayRef<char>,
                                              bool) {
    auto &lexer = *base->lexer;
    auto &dmtCtx = base->ctx.getCtx<DMTDialectContext>();
    switch (type.type) {
    case DMT_SAT_VAR.type:
      return dmtCtx.getStore<SATVar>().create();
    case DMT_INV.type: {
      DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbropen));
      DYNO_EXPECT(var, parseLit());
      DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbrclose));
      return var.negated();
    }
    case DMT_SAT_CLAUSE.type: {
      SmallVec<SATLit, 16> lits;
      DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbropen));
      if (!lexer.popIf(DynoLexer::op_rbrclose)) {
        do {
          DYNO_EXPECT(var, parseLit());
          lits.push_back(var.getLit());
        } while (lexer.popIf(DynoLexer::op_comma));
        DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbrclose));
      }
      auto scope = dmtCtx.getStore<SATClause>().bind();
      return DMTBuilder{base->ctx}.createClause(lits);
    }
    default:
      return nullref;
    }
  }
};

} // namespace dyno
