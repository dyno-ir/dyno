#pragma once
#include "dyno/DialectInfo.h"
#include "dyno/InstrPrinter.h"
#include "dyno/Obj.h"
#include "dyno/Parser.h"
#include "op/Function.h"
#include "op/IDs.h"
#include "op/MapObj.h"
#include "op/OpContext.h"
#include "support/Lexer.h"
#include "support/TemplateUtil.h"

namespace dyno {
class OpDialectPrinter {
public:
  static constexpr DialectID dialect{DIALECT_OP};
  PrinterBase *base;
  OpDialectPrinter(PrinterBase *base) : base(base) {
    base->interfaces.registerVal<PrinterBase::type::print_fn>(
        dialect,
        CallableRef{this, BindMethod<&OpDialectPrinter::printType>::fv});
  }

  bool printType(FatDynObjRef<> ref, bool didIntroduce) {
    auto &str = base->str;

    switch (ref.getTyID()) {
    case OP_MAP.type: {
      auto asMap = ref.as<MapRef>();
      bool first = true;
      base->printType(OP_MAP);
      std::print(str, "(");
      for (auto [key, value] : asMap->data) {
        if (!first)
          std::print(str, ", ");
        std::print(str, "\"{}\" : \"{}\"", key, value);
        first = false;
      }
      std::print(str, ")");
      break;
    }
    case OP_STRING.type: {
      auto asString = ref.as<StringObjRef>();
      // todo: escapes and multiline string literal if this has illegal chars.
      base->printType(OP_STRING);
      std::print(str, "(\"{}\")", asString->data);
      break;
    }
    case OP_FUNC.type: {
      auto asFunc = ref.as<FunctionRef>();
      base->printType(OP_FUNC);
      std::print(str, "(\"{}\")", asFunc->name);
      break;
    }

    default:
      return false;
    }
    return true;
  }
};

class OpDialectParser {
  ParserBase *base;
  // todo: real reference wrapper
public:
  static constexpr DialectID dialect{DIALECT_OP};
  OpDialectParser(ParserBase *base) : base(base) {
    base->interfaces.template registerVal<typename ParserBase::obj_parse_fn>(
        dialect, CallableRef{this, BindMethod<&OpDialectParser::parseObj>::fv});
  }

  Result<FatDynObjRef<>, ParseError> parseObj(DialectType type,
                                              ArrayRef<char> name, bool isDef) {
    DynoLexer &lexer = *base->lexer;

    switch (type.type) {
    case OP_MAP.type: {
      DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbropen));
      std::map<std::string, std::string> map;
      while (lexer.peekIs(Token::STRING_LITERAL)) {
        auto key = lexer.Pop().strLit.value;
        DYNO_EXPECT(lexer.popExpect(DynoLexer::op_colon));
        DYNO_EXPECT(valTok, lexer.popExpect(Token::STRING_LITERAL,
                                            Token::INLINE_CODE_LITERAL));
        map.insert(std::make_pair(key, valTok.strLit.value));
        if (!lexer.popIf(DynoLexer::op_comma))
          break;
      }
      DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbrclose));
      return base->ctx.getStore<MapObj>().create(std::move(map));
    }

    case OP_STRING.type: {
      DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbropen));
      DYNO_EXPECT(strTok, lexer.popExpect(Token::STRING_LITERAL));
      std::string val{strTok.strLit.value};
      DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbrclose));
      return base->ctx.getStore<StringObj>().create(std::move(val));
    }

    case OP_FUNC.type: {
      if (lexer.popIf(DynoLexer::op_rbropen)) {
        DYNO_EXPECT(strTok, lexer.popExpect(Token::STRING_LITERAL));
        name = strTok.strLit.value;
        DYNO_EXPECT(lexer.popExpect(DynoLexer::op_rbrclose));
      }
      return base->ctx.getStore<Function>().create(name, &base->ctx);
    }

    default:
      return nullref;
    }
  }
};
}; // namespace dyno
