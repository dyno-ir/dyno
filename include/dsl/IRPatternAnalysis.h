#pragma once

#include "dsl/DSLInstr.h"
#include "dsl/DSLResult.h"
#include "support/MacroUtil.h"

namespace dyno {

struct IRCapture {
  StringObjRef name;
  bool isOpc;
};

class IRPatternAnalysis {
  SmallVec<std::pair<DSLVarInstrRef, bool>, 8> references;

  auto findCapture(StringObjRef name) {
    return Range{captures}.find_if([&](const IRCapture &capture) {
      return capture.name->data == name->data;
    });
  }
  ElabResult visit(DSLValue value, bool opcPos, bool inAlt) {
    InstrRef instr = value.getDefI();
    ElabError invalid{ElabError::Kind::InvalidIRPattern, instr};
    switch (*instr.getDialectOpcode()) {
    case *DSL_REGEX_ANY:
      return {};
    case *DSL_IR_PAT_OPC:
      if (!opcPos)
        return invalid;
      return {};
    case *DSL_VAR:
      references.push_back({instr.as<DSLVarInstrRef>(), inAlt});
      [[fallthrough]];
    case *DSL_IR_PAT_TY:
    case *DSL_IR_PAT_OBJ:
      if (opcPos)
        return invalid;
      return {};
    case *DSL_REGEX_NAME: {
      auto named = instr.as<DSLRegexNameInstrRef>();
      StringObjRef name = named.getName();
      if (inAlt)
        return ElabError{ElabError::Kind::AlternativeCaptures, instr, nullref,
                         nullref, name};
      captures.push_back({name, opcPos});
      return visit(named.getPattern(), opcPos, inAlt);
    }
    case *DSL_REGEX_OR:
      for (auto element : instr.as<DSLRegexInstrRef>().getElements())
        DYNO_EXPECT(visit(element, opcPos, true));
      return {};
    case *DSL_REGEX_STAR:
    case *DSL_REGEX_PLUS:
    case *DSL_REGEX_SEQ:
    case *DSL_REGEX_UNORDERED:
    case *DSL_REGEX_DEF:
    case *DSL_REGEX_USE:
      if (opcPos)
        return invalid;
      for (auto element : instr.as<DSLRegexInstrRef>().getElements())
        DYNO_EXPECT(visit(element, false, inAlt));
      return {};
    default:
      return invalid;
    }
  }

public:
  SmallVec<IRCapture, 8> captures;

  ElabResult run(BlockRef body) {
    for (auto instr : body) {
      auto patInstr = instr.dyn_as<DSLIRPatInstrInstrRef>();
      if (!patInstr)
        continue;
      DYNO_EXPECT(visit(patInstr.getOpc(), true, false));
      if (patInstr.hasOps())
        DYNO_EXPECT(visit(patInstr.getOps(), false, false));
    }
    for (auto [var, inAlt] : references) {
      StringObjRef name = var.getName();
      auto found = findCapture(name);
      if (found != captures.end() && found->isOpc)
        return ElabError{ElabError::Kind::OpcReference, var, nullref, nullref,
                         name};
      if (found != captures.end())
        continue;
      if (inAlt)
        return ElabError{ElabError::Kind::AlternativeCaptures, var, nullref,
                         nullref, name};
      captures.push_back({name, false});
    }
    return {};
  }
};

} // namespace dyno
