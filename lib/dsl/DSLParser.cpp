#include "dsl/DSLParser.h"
#include "dsl/DSLInstr.h"
#include "op/IDs.h"
#include <algorithm>
#include <limits>

using namespace dyno;

namespace {
struct BinaryOp {
  uint32_t token;
  DialectOpcode opc;
  DSLParser::Precedence prec;
};
} // namespace

static constexpr BinaryOp binaryOps[] = {
    {DynoLexer::op_star, DSL_MUL, DSLParser::PREC_MUL},
    {DynoLexer::op_plus, DSL_ADD, DSLParser::PREC_ADD},
    {DynoLexer::op_minus, DSL_SUB, DSLParser::PREC_ADD},
    {DynoLexer::op_lsh, DSL_SHL, DSLParser::PREC_SHIFT},
    {DynoLexer::op_rsh, DSL_SHR, DSLParser::PREC_SHIFT},
    {DynoLexer::op_lt, DSL_LT, DSLParser::PREC_RELATIONAL},
    {DynoLexer::op_gt, DSL_GT, DSLParser::PREC_RELATIONAL},
    {DynoLexer::op_lte, DSL_LE, DSLParser::PREC_RELATIONAL},
    {DynoLexer::op_gte, DSL_GE, DSLParser::PREC_RELATIONAL},
    {DynoLexer::op_eqeq, DSL_EQ, DSLParser::PREC_EQUALITY},
    {DynoLexer::op_neq, DSL_NE, DSLParser::PREC_EQUALITY},
    {DynoLexer::op_and, DSL_AND, DSLParser::PREC_BIT_AND},
    {DynoLexer::op_or, DSL_OR, DSLParser::PREC_BIT_OR},
    {DynoLexer::op_eq, DSL_ASSIGN, DSLParser::PREC_ASSIGN},
    {DynoLexer::op_colon, DSL_ANNOTATE, DSLParser::PREC_ANNOTATE},
    {DynoLexer::op_comma, DSL_TUPLE, DSLParser::PREC_TUPLE},
    {DynoLexer::op_rarrow, DSL_FUNC, DSLParser::PREC_FUNC},
};

constexpr DSLParser::Precedence DSLParser::getPrecedence(DialectOpcode opc) {
  if (opc == DSL_APPLY)
    return PREC_APPLY;
  for (auto op : binaryOps)
    if (op.opc == opc)
      return op.prec;
  return PREC_NONE;
}

constexpr DialectOpcode DSLParser::getUnaryOpc(const Token &tok) {
  switch (tok.type) {
  case DynoLexer::op_minus:
    return DSL_NEG;
  case DynoLexer::op_exmark:
    return DSL_NOT;
  default:
    return DialectOpcode::invalid();
  }
}

constexpr DialectOpcode DSLParser::getBinaryOpc(const Token &tok) {
  for (auto op : binaryOps)
    if (op.token == tok.type)
      return op.opc;
  return DialectOpcode::invalid();
}

constexpr bool DSLParser::isRightAssoc(Precedence prec) {
  return prec == PREC_ASSIGN || prec == PREC_FUNC;
}

SimpleDebugInfo DSLParser::peekSource() {
  lex.Peek();
  auto position = [&](size_t offset) {
    auto it = std::upper_bound(lineStarts.begin(), lineStarts.end(), offset);
    auto index = size_t(it - lineStarts.begin() - 1);
    return std::pair{uint32_t(index + 1),
                     uint32_t(offset - lineStarts[index] + 1)};
  };
  auto [line, col] = position(lex.lastState.i);
  auto [endLine, endCol] = position(lex.state.i);
  return {true, lex.path, line, col, endLine, endCol};
}

static DSLValue getBuiltinValue(uint32_t token) {
  switch (token) {
  case DynoLexer::kw_int:
    return dsl_int_ctor;
  case DynoLexer::kw_uint:
    return dsl_uint_ctor;
  case DynoLexer::kw_typeof:
    return dsl_typeof;
  case DynoLexer::kw_int32:
    return DSLIntRef(32);
  case DynoLexer::kw_uint32:
    return DSLIntRef(32, false);
  case DynoLexer::kw_int8:
    return DSLIntRef(8);
  case DynoLexer::kw_int16:
    return DSLIntRef(16);
  case DynoLexer::kw_int64:
    return DSLIntRef(64);
  case DynoLexer::kw_uint8:
    return DSLIntRef(8, false);
  case DynoLexer::kw_uint16:
    return DSLIntRef(16, false);
  case DynoLexer::kw_uint64:
    return DSLIntRef(64, false);
  case DynoLexer::kw_bool:
    return dsl_bool;
  case DynoLexer::kw_string:
    return dsl_string;
  case DynoLexer::kw_typename:
    return dsl_typename;
  default:
    return nullref;
  }
}

DSLParser::ParseResult DSLParser::parseAtom(ExprContext context) {
  DYNO_EXPECT(tok, lex.peekExpect());
  auto source = sourceScope(peekSource());
  if (DSLValue builtin = getBuiltinValue(tok.type)) {
    lex.Pop();
    return builtin;
  }
  switch (tok.type) {
  case DynoLexer::op_rbropen: {
    lex.Pop();
    if (lex.popIf(DynoLexer::op_rbrclose))
      return dsl_unit;
    DYNO_EXPECT(expr, parseExpr(PREC_NONE, context));
    DYNO_EXPECT(lex.popExpect(DynoLexer::op_rbrclose));
    return expr;
  }
  case DynoLexer::kw_auto:
    lex.Pop();
    return build.buildOp(DSL_AUTO, {}).def()->fat();
  case Token::INT_LITERAL: {
    if (tok.intLit.value > uint32_t(std::numeric_limits<int32_t>::max()))
      return error("integer literal does not fit int32; use a sized literal");
    lex.Pop();
    return build.buildIntLit(ConstantRef::fromU32(tok.intLit.value), true)
        .def()
        ->fat();
  }
  case Token::BIG_INT_LITERAL: {
    lex.Pop();
    BigInt value(*tok.bigIntLit.value);
    if (tok.bigIntLit.isUnsized) {
      if (value.getNumBits() > 32)
        return error("integer literal exceeds 32 bits; use a sized literal");
      BigInt::resizeOp4S(value, value, 32, tok.bigIntLit.isSigned);
    }
    auto constant = ctx.getStore<Constant>().findOrInsert(value);
    return build.buildIntLit(constant, tok.bigIntLit.isSigned).def()->fat();
  }
  case DynoLexer::kw_true:
  case DynoLexer::kw_false:
    lex.Pop();
    return build
        .buildOp(DSL_BOOL_LIT,
                 {ConstantRef::fromBool(tok.type == DynoLexer::kw_true)})
        .def()
        ->fat();
  case Token::IDENTIFIER: {
    lex.Pop();
    std::string_view ident = lex.GetIdent(tok.ident.idx);
    auto name = ctx.getStore<StringObj>().create(std::string(ident));
    return build.buildOp(DSL_VAR, {name}).def()->fat();
  }
  case Token::STRING_LITERAL: {
    lex.Pop();
    auto str = ctx.getStore<StringObj>().create(std::string(tok.strLit.value));
    return build.buildOp(DSL_STRING_LIT, {str}).def()->fat();
  }
  case DynoLexer::op_cbropen: {
    DYNO_EXPECT(block, parseBlock());
    return build.buildBodyOp(DSL_BLOCK, block.as<BlockRef>()).def()->fat();
  }
  case DynoLexer::kw_struct:
  case DynoLexer::kw_ir_match: {
    lex.Pop();
    DYNO_EXPECT(blk, parseBlock());
    DialectOpcode opc =
        tok.type == DynoLexer::kw_struct ? DSL_STRUCT : DSL_IR_MATCH;
    return build.buildBodyOp(opc, blk.as<BlockRef>()).def()->fat();
  }
  case DynoLexer::kw_if: {
    lex.Pop();
    DYNO_EXPECT(cond, parseExpr(PREC_NONE, ExprContext::ControlHeader));
    DYNO_EXPECT(trueBlk, parseBlock());
    if (lex.popIf(DynoLexer::kw_else)) {
      DYNO_EXPECT(falseBlk, parseBlock());
      auto instr = build.buildIfElse(cond, trueBlk.as<BlockRef>(),
                                     falseBlk.as<BlockRef>(), 1);
      return instr.getYieldValue()->fat();
    }
    build.buildIf(cond, trueBlk.as<BlockRef>());
    return dsl_unit;
  }
  default:
    return error("unexpected token in expression");
  }
}

DSLParser::ParseResult DSLParser::parseUnary(ExprContext context) {
  SimpleDebugInfo loc = peekSource();
  DialectOpcode unary = getUnaryOpc(lex.Peek());
  if (unary) {
    lex.Pop();
    DYNO_EXPECT(operand, parseUnary(context));
    auto source = sourceScope(loc);
    return build.buildOp(unary, {operand}).def()->fat();
  }
  DYNO_EXPECT(value, parseAtom(context));
  return parseTightPostfix(value);
}

DSLParser::ParseResult DSLParser::parseTightPostfix(DSLValue value) {
  while (true) {
    auto source = sourceScope(peekSource());
    if (lex.popIf(DynoLexer::op_dot)) {
      DYNO_EXPECT(name, lex.peekExpect());
      if (name.type != Token::IDENTIFIER)
        return error("expected a member name");
      auto label = ctx.getStore<StringObj>().create(
          std::string(std::string_view(lex.GetIdent(name.ident.idx))));
      lex.Pop();
      value = build.buildOp(DSL_ACCESS, {value, label}).def()->fat();
      continue;
    }
    if (!lex.peekIs(DynoLexer::op_rbropen) ||
        lex.lastState.i != lex.preWhitespaceState.i)
      return value;
    DYNO_EXPECT(arg, parseAtom());
    value = build.buildOp(DSL_APPLY, {value, arg}).def()->fat();
  }
}

DSLParser::ParseResult DSLParser::parseFunction(DSLValue pattern,
                                                Precedence prec) {
  BlockRef body;
  if (lex.peekIs(DynoLexer::op_cbropen)) {
    DYNO_EXPECT(parsed, parseBlock());
    body = parsed.as<BlockRef>();
  } else {
    body = build.cfg.createBlock();
    auto insertion = build.changeInsertIt(body);
    DYNO_EXPECT(result, parseExpr(prec));
    build.buildYield(result);
  }
  {
    auto insertion = build.changeInsertIt(body.begin());
    InstrRef instr = build.buildParam(pattern);
    if (auto value = pattern.dyn_as<DSLValRef>()) {
      // Attribute PARAM to its pattern rather than the function arrow.
      SourceLocInfo<Instr> &sources =
          ctx.getCtx<CoreDialectContext>().instrSourceLocInfo;
      sources.resetDebugInfo(instr);
      sources.copyDebugInfo(value.getDefI(), instr);
    }
  }
  return build.buildBodyOp(DSL_FUNC, body).def()->fat();
}

bool DSLParser::startsArg(const Token &tok) {
  // TODO: Add !/enum/while/for/list/match.
  // - is sub and { is struct instance. need to be paranthesized as arg.
  switch (tok.type) {
  case Token::IDENTIFIER:
  case Token::INT_LITERAL:
  case Token::BIG_INT_LITERAL:
  case Token::STRING_LITERAL:
  case DynoLexer::op_rbropen:
  case DynoLexer::kw_struct:
  case DynoLexer::kw_ir_match:
  case DynoLexer::kw_if:
  case DynoLexer::kw_auto:
    return true;
  default:
    return DynoLexer::isBuiltinVal(tok.type);
  }
}

DSLParser::ParseResult DSLParser::parseExpr(Precedence prec,
                                            ExprContext context,
                                            DialectOpcode stmtBinding) {
  DYNO_EXPECT(lhs, parseUnary(context));
  DialectOpcode prevOpc = DialectOpcode::invalid();
  SimpleDebugInfo opLoc;
  SmallVec<DSLValue, 4> operands{lhs};
  auto buildOp = [&]() -> DSLValue {
    if (operands.size() == 1)
      return operands[0];
    auto source = sourceScope(opLoc);
    DSLValue value = context == ExprContext::Type && prevOpc == DSL_TUPLE
                         ? DSLValue(build.buildTypeExpr(DSL_TUPLE, operands))
                         : build.buildOp(prevOpc, operands).def()->fat();
    operands.clear();
    operands.push_back(value);
    prevOpc = DialectOpcode::invalid();
    return value;
  };
  while (true) {
    Token tok = lex.Peek();
    SimpleDebugInfo loc = peekSource();
    if (tok.type == DynoLexer::op_cbropen && prec <= PREC_APPLY &&
        context == ExprContext::Normal) {
      DSLValue target = buildOp();
      auto source = sourceScope(loc);
      DYNO_EXPECT(body, parseBlock());
      DSLValue instance =
          build.buildBodyOp(DSL_INSTANCE, body.as<BlockRef>(), {target})
              .def()
              ->fat();
      DYNO_EXPECT(value, parseTightPostfix(instance));
      operands[0] = value;
      continue;
    }
    DialectOpcode opc = getBinaryOpc(tok);
    bool application = !opc && startsArg(tok);
    if (application)
      opc = DSL_APPLY;
    Precedence opcPrec = getPrecedence(opc);
    if (!opc || opcPrec < prec) {
      if (stmtBinding && prevOpc == DSL_ASSIGN &&
          tok.type == DynoLexer::op_semicolon)
        prevOpc = stmtBinding;
      return buildOp();
    }
    if (prevOpc && (prevOpc != opc || opc != DSL_TUPLE))
      buildOp();
    if (!application)
      lex.Pop();
    Precedence newPrec =
        isRightAssoc(opcPrec) ? opcPrec : Precedence(opcPrec + 1);
    auto source = sourceScope(loc);
    if (opc == DSL_FUNC &&
        (context == ExprContext::Type ||
         (operands[0].is<DSLTypeRef>() && !operands[0].is<DSLUnitRef>()))) {
      DSLValue param = buildOp();
      DYNO_EXPECT(ret, parseExpr(newPrec, ExprContext::Type));
      operands[0] = build.buildTypeExpr(DSL_FUNC, {ret, param});
      continue;
    }
    if (opc == DSL_FUNC) {
      DYNO_EXPECT(function, parseFunction(buildOp(), newPrec));
      operands[0] = function;
      continue;
    }
    ExprContext rhsContext = opc == DSL_ANNOTATE ? ExprContext::Type : context;
    if (auto annotation = operands[0].getDefI<DSLAnnotateInstrRef>();
        opc == DSL_ASSIGN && annotation &&
        annotation.getTyExpr().is<DSLTypenameRef>())
      rhsContext = ExprContext::Type;
    DYNO_EXPECT(rhs, parseExpr(newPrec, rhsContext));
    prevOpc = opc;
    opLoc = loc;
    operands.push_back(rhs);
  }
}

DSLParser::ParseResult DSLParser::parseStmt() {
  auto source = sourceScope(peekSource());
  if (lex.popIf(DynoLexer::kw_return)) {
    DSLValue value = dsl_unit;
    if (!lex.popIf(DynoLexer::op_semicolon)) {
      DYNO_EXPECT(expr, parseExpr());
      value = expr;
      DYNO_EXPECT(lex.popExpect(DynoLexer::op_semicolon));
    }
    build.buildReturn(value);
    return dsl_unit;
  }
  bool isLet = lex.popIf(DynoLexer::kw_let);
  DialectOpcode binding = isLet ? DSL_LET : DSL_DEF;
  DYNO_EXPECT(expr, parseExpr(PREC_NONE, ExprContext::Normal, binding));
  if (!isLet && lex.peekIs(DynoLexer::op_cbrclose)) {
    build.buildYield(expr);
    return dsl_unit;
  }
  if (!isLet && expr.is<DSLUnitRef>()) {
    lex.popIf(DynoLexer::op_semicolon);
    return dsl_unit;
  }
  DYNO_EXPECT(lex.popExpect(DynoLexer::op_semicolon));
  if (InstrRef def = expr.getDefI(); def && def.isOpc(binding))
    return dsl_unit;
  if (isLet)
    return error("expected a binding with an initializer");
  build.buildOp(DSL_LET,
                {ctx.getStore<StringObj>().create(StringRef("_")), expr});
  return dsl_unit;
}

DSLParser::ParseResult DSLParser::parseStmts() {
  BlockRef blk = build.cfg.createBlock();
  auto insertion = build.changeInsertIt(blk);
  while (!lex.peekIs(Token::NONE, DynoLexer::op_cbrclose)) {
    DYNO_EXPECT(parseStmt());
  }
  return blk;
}

DSLParser::ParseResult DSLParser::parseBlock() {
  auto source = sourceScope(peekSource());
  DYNO_EXPECT(lex.popExpect(DynoLexer::op_cbropen));
  DYNO_EXPECT(res, parseStmts());
  DYNO_EXPECT(lex.popExpect(DynoLexer::op_cbrclose));
  auto block = res.as<BlockRef>();
  InstrRef terminator = block.getTerminator();
  if (!terminator || !terminator.isOpc(OP_YIELD, OP_RETURN)) {
    auto insertion = build.changeInsertIt(block);
    build.buildYield(dsl_unit);
  }
  return res;
}
