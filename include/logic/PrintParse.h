#pragma once

#include "logic/IDs.h"
#include "logic/LogicContext.h"
#include "logic/LogicGraph.h"
#include "dyno/DialectInfo.h"
#include "dyno/IDImpl.h"
#include "dyno/InstrPrinter.h"
#include "dyno/Obj.h"
#include "dyno/Parser.h"
#include "op/PrintParse.h"
#include "support/Lexer.h"
#include "support/MacroUtil.h"
#include "support/Result.h"

namespace dyno {

class LogicDialectPrinter {
public:
  static constexpr DialectID dialect{DIALECT_LOGIC};
  PrinterBase *base;

  LogicDialectPrinter(PrinterBase *base) : base(base) {
    base->interfaces.registerVal<PrinterBase::type::print_fn>(
        DIALECT_LOGIC,
        CallableRef{this,
                    BindMethod<&LogicDialectPrinter::printLogicType>::fv});
    base->interfaces.registerVal<PrinterBase::name_fn>(
        DIALECT_LOGIC,
        CallableRef{this, BindMethod<&LogicDialectPrinter::getLogicName>::fv});
  }

  std::optional<IntroducedName> getLogicName(FatDynObjRef<> ref) {
    switch (ref.getTyID()) {
    case LOGIC_GRAPH.type:
      return IntroducedName{ref.getObjID(), std::to_array("g\0\0")};
    case LOGIC_BIT.type:
      return IntroducedName{ref.getObjID().num >> LogicBitRef::ID_SHIFT,
                            std::to_array("n\0\0")};
    default:
      return std::nullopt;
    }
  }

  bool printLogicType(FatDynObjRef<> ref, bool didIntroduce) {
    switch (ref.getTyID()) {
    case LOGIC_GRAPH.type: {
      auto graphRef = ref.as<LogicGraphRef>();
      base->str << "logic.graph";
      for (auto bit : graphRef->graph.bits())
        if (bit.hasSingleDef())
          base->introduceNameFor(bit);
      base->str << " {\n";
      base->indentPrint.addIndent();
      ContextPrinterWrapper<CoreDialectPrinter, OpDialectPrinter,
                            LogicDialectPrinter>
          graphPrinter{graphRef->graph.ctx, base->str};
      graphPrinter.setDefaultDialects({DIALECT_CORE, DIALECT_OP, DIALECT_HW});
      graphPrinter.indentPrint.indent = base->indentPrint.indent;
      for (auto instr : graphRef->graph.instrs()) {
        graphPrinter.indentPrint.printIndent();
        graphPrinter.printInstr(instr);
      }
      base->indentPrint.removeIndent();
      base->indentPrint.printIndent();
      base->str << "}";

      break;
    }
    case LOGIC_BIT.type: {
      auto bit = ref.as<LogicBitRef>();
      if (bit.idx() == 0) {
        base->str << (bit.invert() ? "logic.true" : "logic.false");
        break;
      }
      if (didIntroduce) {
        assert(!bit.invert());
        base->str << "logic.bit";
        break;
      }
      if (bit.invert())
        base->str << "logic.inv(";
      base->printRefOrUse(bit.nonInverted(), true);
      if (bit.invert())
        base->str << ")";

      break;
    }
    default:
      return false;
    }
    return true;
  }
};

class LogicDialectParser {
  ParserBase *base;

public:
  static constexpr DialectID dialect{DIALECT_LOGIC};

  explicit LogicDialectParser(ParserBase *base) : base(base) {
    base->interfaces.registerVal<ParserBase::obj_parse_fn>(
        DIALECT_LOGIC,
        CallableRef{this, BindMethod<&LogicDialectParser::parseLogic>::fv});
  }

  Result<FatDynObjRef<>, ParseError>
  parseLogic(DialectType type, ArrayRef<char> name, bool isDef) {
    switch (type.type.num) {
    case LOGIC_GRAPH.type.num: {
      auto graphRef = base->ctx.getStore<LogicGraphObj>().create(
          base->ctx.getCtx<CoreDialectContext>().symbols);
      if (base->lexer->peekIs(DynoLexer::op_cbropen, DynoLexer::op_rbropen)) {
        Parser<CoreDialectParser, OpDialectParser, LogicDialectParser>
            graphParser{graphRef->graph.ctx};
        for (auto [idx, ref] : base->identMap.entries())
          graphParser.identMap.insertOrAssign(idx, std::move(ref));
        graphParser.forwardDef = base->forwardDef;
        graphParser.lexer.set(&*base->lexer);
        uint32_t openType = base->lexer->Peek().type;
        if (auto res = graphParser.parseBlockContents(graphRef, openType); !res)
          return std::move(res.error());
        for (auto [idx, ref] : graphParser.identMap.entries()) {
          base->identMap.insertOrAssign(idx, std::move(ref));
          if (graphParser.forwardDef.getDyn(idx))
            base->forwardDef.setDyn(idx);
        }
      }
      return graphRef;
    }
    case LOGIC_BIT.type.num: {
      return base->ctx.getCtx<LogicGraphContext>()
          .getStore<LogicBit>()
          .create();
    }
    case LOGIC_INV.type.num: {
      DYNO_EXPECT(base->lexer->popExpect(DynoLexer::op_rbropen));
      DYNO_EXPECT(ref, base->parseUseOperand());
      DYNO_EXPECT(base->lexer->popExpect(DynoLexer::op_rbrclose));
      auto bit = ref.dyn_as<LogicBitRef>();
      if (!bit)
        return base->lexer->makeErrorOnPeekToken(
            "logic.inv operand is not logic.bit");
      return bit.inverted();
    }
    case LOGIC_TRUE.type.num: {
      return base->ctx.getCtx<LogicGraphContext>().getStore<LogicBit>().resolve(
          ObjRef<LogicBit>{ObjID{1}});
    }
    case LOGIC_FALSE.type.num: {
      return base->ctx.getCtx<LogicGraphContext>().getStore<LogicBit>().resolve(
          ObjRef<LogicBit>{ObjID{0}});
    }
    default:
      return nullref;
    }
  }
};

} // namespace dyno
