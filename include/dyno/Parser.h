#pragma once
#include "dyno/CFG.h"
#include "dyno/Context.h"
#include "dyno/DebugInfo.h"
#include "dyno/DialectInfo.h"
#include "dyno/IDImpl.h"
#include "dyno/IDs.h"
#include "dyno/Instr.h"
#include "dyno/Interface.h"
#include "dyno/Lexer.h"
#include "dyno/Obj.h"
#include "support/ErrorRecovery.h"
#include "support/Lexer.h"
#include "support/RTTI.h"
#include "support/Result.h"
#include "support/SmallVec.h"
#include "support/StringRef.h"
#include "support/TempBind.h"
#include "support/TemplateUtil.h"
#include "support/Tokenizer.h"
#include "support/VectorLUT.h"
#include <string>

namespace dyno {

class ParserBase {
public:
  VectorLUT<FatDynObjRef<>> identMap;
  UnsizedBitSet<Vec<uint64_t>> forwardDef;

  TempBindPtr<DynoLexer> lexer;
  using obj_parse_fn = CallableRef<Result<FatDynObjRef<>, ParseError>(
      DialectType type, ArrayRef<char> name, bool isDef)>;
  Interfaces<NUM_DIALECTS, obj_parse_fn> interfaces;
  Context &ctx;

  auto &getInstrs() { return ctx.getStore<Instr>(); }
  auto &getConstants() { return ctx.getStore<Constant>(); }
  auto &getCFG() { return ctx.getCtx<CoreDialectContext>().cfg; }

  struct ParseOperand {
    FatDynObjRef<> ref;
    bool isDef;
  };

protected:
  Result<FatDynObjRef<>, ParseError> parseObject(ArrayRef<char> name,
                                                 bool isDef) {
    DYNO_EXPECT(type, lexer->popExpectType());
    auto fn = interfaces.template getVal<obj_parse_fn>(type.getDialectID());
    assert(fn);
    auto res = fn(type, std::string_view{name}, isDef);
    // nullref as quick not implemented so we don't dupe the string everywhere
    if (res && !*res)
      return lexer->makeErrorOnPeekToken("parsing object not implemented");
    return res;
  }

  Result<ParseOperand, ParseError> parseConstantOperand() {
    DYNO_EXPECT(lexer->popExpect(DynoLexer::op_hash));
    DYNO_EXPECT(litTok, lexer->popExpect(Token::BIG_INT_LITERAL));
    return ParseOperand{getConstants().findOrInsert(*litTok.bigIntLit.value),
                        false};
  }

  Result<ParseOperand, ParseError> parseNamedObject() {
    DYNO_EXPECT(ident, lexer->popExpect(Token::PCT_IDENTIFIER));

    bool isDef = false;
    FatDynObjRef<> obj = nullref;

    auto ref = identMap.find(ident.ident.idx);
    auto identStr = lexer->GetIdent(ident.ident.idx);
    assert(identStr[0] == '%');
    identStr = identStr.substr(1);

    if (lexer->popIf(DynoLexer::op_colon)) {
      auto isFwdDef = forwardDef.getDyn(ident.ident.idx);
      if (!isFwdDef) {
        isDef = !lexer->popIf(DynoLexer::op_qmark);

        DYNO_EXPECT(newObj, parseObject(ArrayRef(identStr), isDef));
        obj = newObj;

        identMap.insertOrAssign(ident.ident.idx, FatDynObjRef{obj});

        if (!isDef)
          forwardDef.setDyn(ident.ident.idx);
      } else {
        if (lexer->peekExpectType()) {
          DYNO_EXPECT(unusedObj, parseObject(ArrayRef(identStr), true));
          ctx.destroy(unusedObj);
        }
        isDef = true;
        obj = *ref;
      }
    } else {
      if (!ref)
        return lexer->makeErrorOnPeekToken("undefined value");
      obj = *ref;
    }

    return ParseOperand{obj, isDef};
  }

public:
  Result<ParseOperand, ParseError> parseOperand() {
    auto tok = lexer->Peek();
    if (tok.type == DynoLexer::op_hash)
      return parseConstantOperand();

    if (tok.type == Token::PCT_IDENTIFIER)
      return parseNamedObject();

    if (tok.type == DynoLexer::op_colon) {
      lexer->Pop();
      DYNO_EXPECT(ref, parseObject(ArrayRef<char>::emptyRef(), true));
      return ParseOperand{ref, true};
    }

    if (lexer->peekExpectType()) {
      DYNO_EXPECT(ref, parseObject(ArrayRef<char>::emptyRef(), false));
      return ParseOperand{ref, false};
    }

    return lexer->makeErrorOnPeekToken(
        "invalid operand (expected constant or identifier)");
  }

  Result<FatDynObjRef<>, ParseError> parseUseOperand() {
    auto state = lexer->getState();
    DYNO_EXPECT(operand, parseOperand());
    if (operand.isDef)
      return lexer->makeErrorStartingAtToLast(state, "expected use operand");
    return operand.ref;
  }

  template <typename BlockT>
  Result<void, ParseError>
  parseBlockContents(BlockT block, uint32_t openType = DynoLexer::op_cbropen) {
    uint32_t close;
    if (openType == DynoLexer::op_cbropen)
      close = DynoLexer::op_cbrclose;
    else if (openType == DynoLexer::op_rbropen)
      close = DynoLexer::op_rbrclose;
    else
      return lexer->makeErrorOnPeekToken("invalid block bracket");
    DYNO_EXPECT(lexer->popExpect(openType));

    while (!lexer->popIf(close)) {
      DYNO_EXPECT(instr, parseInstr());
      block.append(instr);
    }

    return {};
  }

protected:
  Result<void, ParseError> parseSourceLoc(InstrRef instr) {
    DYNO_EXPECT(tok, lexer->peekExpect(Token::STRING_LITERAL));
    auto pos = tok.strLit.value.find_first_of(':');
    auto file = tok.strLit.value.substr(0, pos);
    auto lines = tok.strLit.value.substr(pos);
    auto linesSplit = Tokenizer{lines, ".-:"};
    SmallVec<uint32_t, 4> lineNums;
    bool bad = false;
    lineNums.push_back_range(
        Range{linesSplit}.transform([&bad](size_t, std::string_view view) {
          uint32_t val;
          auto res =
              std::from_chars(view.data(), view.data() + view.size(), val);
          if (res.ec != std::errc())
            bad = true;
          return val;
        }));
    if (bad)
      return lexer->makeErrorOnPeekToken("invalid line numbers");

    // ignore actual syntax, just assume
    // 1: line
    // 2: line + col
    // 3: line, start col, end col
    // 4: all
    auto sz = lineNums.size();
    lineNums.resize(4);
    switch (sz) {
    case 1:
      lineNums[2] = lineNums[0];
      lineNums[1] = 0;
      lineNums[2] = 0;
      break;
    case 2:
      lineNums[2] = lineNums[0];
      lineNums[3] = lineNums[1];
      break;
    case 3:
      // make end col num
      lineNums[3] = lineNums[2];
      // all on one line
      lineNums[2] = lineNums[0];
      break;
    case 4:
      break;
    default:
      return lexer->makeErrorOnPeekToken("invalid line numbers");
    }

    lexer->Pop();
    ctx.getCtx<CoreDialectContext>().instrSourceLocInfo.addSrcLoc(
        instr, file, lineNums[0], lineNums[1], lineNums[2], lineNums[3]);
    return {};
  }

  Result<InstrRef, ParseError> parseInstr() {
    auto startLineCol = lexer->getStartOfPeekTokenLineCol();

    DYNO_EXPECT(opc, lexer->popExpectOpcode());

    SmallVec<FatDynObjRef<>, 16> operands;
    unsigned numDefs = 0;

    SmallVec<BlockRef, 4> defBlocks;

    // continue parsing operands if we see #, : (anon def), %ident (ref or def)
    // or a valid object type (anon use)
    while (lexer->peekIs(DynoLexer::op_hash, DynoLexer::op_colon,
                         Token::PCT_IDENTIFIER) ||
           lexer->peekExpectType()) {
      DYNO_EXPECT(op, parseOperand());
      if (op.isDef) {
        if (numDefs != operands.size()) {
          return lexer->makeErrorOnPeekToken(
              "invalid def operand position (all def "
              "operands must be leading)");
        }
        numDefs++;
        if (auto asBlock = op.ref.template dyn_as<BlockRef>())
          defBlocks.emplace_back(asBlock);
      }
      operands.emplace_back(op.ref);

      if (!lexer->popIf(DynoLexer::op_comma))
        break;
    }

    for (auto block : defBlocks)
      DYNO_EXPECT(parseBlockContents(block));

    auto instr = getInstrs().create(operands.size(), opc);
    auto ib = InstrBuilder{instr};

    ib.addRefs(Range{operands.begin(), operands.begin() + numDefs});
    ib.other();
    ib.addRefs(Range{operands.begin() + numDefs, operands.end()});

    if (lexer->popIf(DynoLexer::op_sbropen)) {
      while (lexer->peekIs(Token::STRING_LITERAL)) {
        DYNO_EXPECT(parseSourceLoc(instr));

        if (!lexer->popIf(DynoLexer::op_comma))
          break;
      }
      DYNO_EXPECT(lexer->popExpect(DynoLexer::op_sbrclose));
    }

    while (lexer->popIf(DynoLexer::op_semicolon))
      ;

    auto endLineCol = lexer->getEndOfTokenLineCol();
    if (ctx.getCtx<CoreDialectContext>()
            .instrSourceLocInfo.getSourceLocs(instr)
            .empty())
      ctx.getCtx<CoreDialectContext>().instrSourceLocInfo.addSrcLoc(
          instr, lexer->path, startLineCol.first, startLineCol.second,
          endLineCol.first, endLineCol.second);
    return instr;
  }

  Result<void, ParseError> parseUsing() {
    DYNO_EXPECT(lexer->popExpect(DynoLexer::kw_using));
    DYNO_EXPECT(dialect, lexer->popExpectDialect());
    lexer->addUsing(dialect);
    return {};
  }

  bool parseInstrs(auto &&onInstr) {
    while (!lexer->peekIs(Token::NONE)) {
      if (lexer->peekIs(DynoLexer::kw_using)) {
        if (auto res = parseUsing(); !res) {
          lexer->printError(res.error());
          return false;
        }
        continue;
      }
      auto instr = parseInstr();
      if (!instr) {
        lexer->printError(instr.error());
        return false;
      }
      onInstr(*instr);
    }
    return true;
  }

public:
  [[nodiscard]] bool parse(ArrayRef<char> src, std::string fileName) {
    DynoLexer lex(ctx.getDialectInfos(), src, std::move(fileName));
    auto bound = lexer.bind(&lex);
    return parseInstrs([](InstrRef) {});
  }

  // parse, inserting into before iter
  [[nodiscard]] bool parse(ArrayRef<char> src, std::string fileName,
                           BlockRef_iterator<true> insert) {
    DynoLexer lex(ctx.getDialectInfos(), src, std::move(fileName));
    auto bound = lexer.bind(&lex);
    bool ok = parseInstrs([&](InstrRef instr) { insert.insertPrev(instr); });
    identMap.clear();
    forwardDef.clear();
    return ok;
  }

  void reset() { identMap.clear(); }

  ParserBase(Context &ctx) : ctx(ctx) {}
};

// Example parser wrapper. Derives from ParserBase and instantiates all dialect
// parser types. Dialect parser constructors register han(dlers in base parser.
// Same pattern used for printer.
template <typename... Parsers> class Parser : public ParserBase {
public:
  std::tuple<Parsers...> parsers;
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wuninitialized"
  // we're just getting the address of dialectInfos.infos
  Parser(Context &context)
      : ParserBase(context),
        parsers{((static_cast<void>(sizeof(Parsers))), this)...} {}
#pragma clang diagnostic pop
};

class CoreDialectParser {
  ParserBase &base;

public:
  static constexpr DialectID dialect{DIALECT_CORE};
  CoreDialectParser(ParserBase *base) : base(*base) {
    base->interfaces.template registerVal<typename ParserBase::obj_parse_fn>(
        DIALECT_CORE,
        CallableRef{this, BindMethod<&CoreDialectParser::parseCore>::fv});
  }

  Result<FatDynObjRef<>, ParseError>
  parseCore(DialectType type, ArrayRef<char> name, bool isDef) {
    assert(type.dialect == DIALECT_CORE);
    switch (type.type) {
    case CORE_BLOCK.type: {
      auto block = base.getCFG().blocks.create(base.getCFG());
      return block;
    }
    case CORE_SYMBOL.type: {
      SSOStringRef nm = name;
      Optional<DialectType> type = nullopt;
      if (base.lexer->popIf(DynoLexer::op_rbropen)) {
        DYNO_EXPECT(nmTok, base.lexer->popExpect(Token::STRING_LITERAL));
        nm = nmTok.strLit.value;
        if (base.lexer->popIf(DynoLexer::op_comma)) {
          DYNO_EXPECT(symbolType, base.lexer->popExpectType());
          type = symbolType;
        }
        DYNO_EXPECT(base.lexer->popExpect(DynoLexer::op_rbrclose));
      }
      auto symb = base.ctx.getStore<Symbol>().findOrInsert(nm);
      if (type != nullopt) {
        if (symb->type && symb->type != type)
          return base.lexer->makeErrorOnPeekToken("symbol type mismatch");
        else
          symb->type = type;
      }
      if (isDef) {
        if (symb->defCtx && symb->defCtx != &base.ctx)
          return base.lexer->makeErrorOnPeekToken(
              "symbol defined in multiple contexts");
        symb->defCtx = &base.ctx;
      }

      return symb;
    }
    }
    return nullref;
  }
};
}; // namespace dyno
