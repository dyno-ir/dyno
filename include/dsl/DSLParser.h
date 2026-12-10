#pragma once

#include "dsl/DSLBuilder.h"
#include "dyno/Instr.h"
#include "dyno/Lexer.h"
#include "dyno/Obj.h"
#include "dyno/Parser.h"
#include "hw/AutoDebugInfo.h"
#include "support/MacroUtil.h"

namespace dyno {

class DSLParser {
public:
  using ParseResult = Result<DSLValue, ParseError>;
  enum Precedence : int {
    PREC_NONE = -1,
    PREC_ASSIGN,
    PREC_FUNC,
    PREC_TUPLE,
    PREC_ANNOTATE,
    PREC_BIT_OR,
    PREC_BIT_AND,
    PREC_EQUALITY,
    PREC_RELATIONAL,
    PREC_SHIFT,
    PREC_ADD,
    PREC_MUL,
    PREC_APPLY
  };

  enum RegexPrecedence : int {
    REGEX_PREC_SEQ,
    REGEX_PREC_UNORDERED,
    REGEX_PREC_NAME,
    REGEX_PREC_OR,
    REGEX_PREC_POSTFIX
  };

  static constexpr Precedence getPrecedence(DialectOpcode opc);
  static constexpr DialectOpcode getUnaryOpc(const Token &tok);
  static constexpr DialectOpcode getBinaryOpc(const Token &tok);
  static constexpr bool isRightAssoc(Precedence prec);

  Context &ctx;
  DynoLexer &lex;
  ParserBase &irParser;
  BuilderStack<DSLBuilder> build;
  AutoDebugInfoStack debugInfo;
  Vec<size_t> lineStarts{0};

  DSLParser(Context &ctx, DynoLexer &lex, ParserBase &irParser)
      : ctx(ctx), lex(lex), irParser(irParser), build(ctx), debugInfo(ctx) {
    for (size_t i = 0; i < lex.src.size(); ++i)
      if (lex.src[i] == '\n')
        lineStarts.push_back(i + 1);
  }

  SimpleDebugInfo peekSource();
  AutoDebugInfoStack::ScopeToken sourceScope(SimpleDebugInfo loc) {
    return debugInfo.addWithToken(loc.name, loc.beginLine, loc.beginCol,
                                  loc.endLine, loc.endCol);
  }
  ParseResult parseFunction(DSLValue pattern, Precedence prec);

  enum class ExprContext { Normal, ControlHeader, Type };

  ParseResult parseAtom(ExprContext context = ExprContext::Normal);

  static bool startsArg(const Token &tok);
  ParseResult parseUnary(ExprContext context = ExprContext::Normal);
  ParseResult parseTightPostfix(DSLValue value);
  ParseResult parseExpr(Precedence prec = PREC_NONE,
                        ExprContext context = ExprContext::Normal,
                        DialectOpcode stmtBinding = DialectOpcode::invalid());

  ParseResult parseStmt();
  ParseResult parseStmts();
  ParseResult parseBlock();
  ParseResult parseIf();

  ParseResult parseIRBlock(DialectOpcode opc);
  ParseResult parseRegex(RegexPrecedence prec, bool opcPos);
  ParseResult parseIRAtom(bool opcPos);
  ParseResult parseCppMacro();

  ParseResult parse() {
    auto bound = irParser.lexer.bind(&lex);
    return parseStmts();
  }

  DSLValue buildValue(DialectOpcode opc, ArrayRef<DSLValue> others) {
    return build.buildOp(opc, others).def()->fat();
  }
  ParseResult error(const char *msg) { return {lex.makeErrorOnPeekToken(msg)}; }
};

}; // namespace dyno
