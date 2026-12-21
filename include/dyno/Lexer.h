#pragma once

#include "dyno/DialectInfo.h"
#include "dyno/IDImpl.h"
#include "dyno/Opcode.h"
#include "support/Lexer.h"
#include "support/Optional.h"
#include "support/VectorLUT.h"

namespace dyno {
class DynoLexer;

template <typename SymbolT> class SymbolResolver {
  VectorLUT<SymbolT> lut;

public:
  void registerOpcodes(DynoLexer &lexer, DialectID dialectID);
  void registerTypes(DynoLexer &lexer, TyID dialectID);

  Optional<SymbolT> resolve(unsigned ident) {
    auto &val = lut.find(ident);
    if (!val)
      return nullopt;
    return *val;
  }
};

class DynoLexer : public Lexer<true, false, true, true> {
public:
  enum OperatorEnum {
    _op_start = Lexer::TOK_OPS_START - 1,
    op_dot,
    op_colon,
    op_comma,
    op_sbropen,
    op_sbrclose,
    op_qmark,
    op_hash,
    op_rbropen,
    op_rbrclose,
    op_cbropen,
    op_cbrclose,
    op_semicolon,
    op_rarrow,
    op_eqeq,
    op_pluscolon,
    op_plus,
    op_minus,
    op_star,
    op_and,
    op_or,
    op_lsh,
    op_rsh,
    op_lte,
    op_gte,
    op_lt,
    op_gt,
    op_eq,
    op_neq,
    op_exmark,
    op_slash,

    _op_end,
    _op_size = _op_end - _op_start - 1
  };

  enum KeywordEnum {
    _kw_start = Lexer::TOK_OPS_START + (_op_size)-1,
    kw_let,
    kw_if,
    kw_else,
    kw_for,
    kw_struct,
    kw_enum,
    kw_fn,
    kw_while,
    kw_return,
    kw_typeof,
    kw_int,
    kw_uint,
    kw_int8,
    kw_int16,
    kw_int32,
    kw_int64,
    kw_uint8,
    kw_uint16,
    kw_uint32,
    kw_uint64,
    kw_bool,
    kw_string,
    kw_typename,
    kw_ir_ref,
    kw_ir_opcode,
    kw_ir_update,
    kw_ir_pattern,
    kw_true,
    kw_false,
    kw_auto,
    kw_ir_match,
    kw_ir_emit,
    kw_ir_reject,
    kw_cpp_macro,

    _kw_end,
    _kw_size = _kw_end - _kw_start - 1
  };

  constexpr static std::array<StringRef, _kw_size> Keywords = {
      "let",       "if",        "else",       "for",      "struct",   "enum",
      "fn",        "while",     "return",     "typeof",   "int",      "uint",
      "int8",      "int16",     "int32",      "int64",    "uint8",    "uint16",
      "uint32",    "uint64",    "bool",       "string",   "typename", "ir_ref",
      "ir_opcode", "ir_update", "ir_pattern", "true",     "false",    "auto",
      "ir_match",  "ir_emit",   "ir_reject",  "cpp_macro"};
  constexpr static std::array<StringRef, _op_size> Operators = {
      ".",  ":",  ",",  "[",  "]",  "?", "#", "(",  ")", "{",
      "}",  ";",  "->", "==", "+:", "+", "-", "*",  "&", "|",
      "<<", ">>", "<=", ">=", "<",  ">", "=", "!=", "!", "/"};

  static constexpr bool isBuiltinVal(uint32_t kind) {
    return kind >= kw_typeof && kind <= kw_false;
  }

  template <typename... Ts> Token popEnsure(Ts...) = delete;
  template <typename... Ts> Token peekEnsure(Ts...) = delete;

  DialectInfos &infos;

  VectorLUT<uint8_t> dialectLUT;

  // these are used for unqualified names. Conflicting names are not resolvable
  // without explicit qualification ()
  SymbolResolver<DialectOpcode> genericOpcResolver;
  SymbolResolver<DialectType> genericTypeResolver;

  // these are used with qualified names.
  Interfaces<MAX_NUM_DIALECTS, SymbolResolver<DialectType>,
             SymbolResolver<DialectOpcode>>
      dialectResolvers;

  void registerDialects() {
    for (auto [dialectIdx, dialect] : Range{infos.dialectInfoArr}.enumerate()) {
      if (!dialect)
        continue;
      auto id = DialectID{DialectID::num_t(dialectIdx)};
      dialectLUT.insert(GetIdentIdx(dialect->name), dialectIdx);
      genericOpcResolver.registerOpcodes(*this, id);
      genericTypeResolver.registerTypes(*this, id);
      auto &specificOpc =
          dialectResolvers.getVal<SymbolResolver<DialectOpcode>>(dialectIdx);
      specificOpc.registerOpcodes(*this, id);
      auto &specificTy =
          dialectResolvers.getVal<SymbolResolver<DialectType>>(dialectIdx);
      specificTy.registerTypes(*this, id);
    }
  }

public:
  DynoLexer(DialectInfos &infos, ArrayRef<char> src, std::string &&fileName)
      : Lexer(src, std::move(fileName), Operators, Keywords), infos(infos) {
    registerDialects();
    this->config.numericParseType = Lexer::Config::NumericParseType::DYNO;
  }

  Result<DialectID, ParseError> popExpectDialect() {
    if (auto dialect = tryPopDialect())
      return *dialect;
    return {makeErrorOnPeekToken("expected dyno dialect")};
  }

  Result<DialectOpcode, ParseError> popExpectOpcode() {
    return popExpectSymbol(genericOpcResolver, "expected dyno opcode");
  }

  Result<DialectType, ParseError> popExpectType() {
    return popExpectSymbol(genericTypeResolver, "expcted dyno type");
  }

  Result<DialectOpcode, ParseError> peekExpectOpcode() {
    auto state = getState();
    DYNO_EXPECT(opc, popExpectOpcode());
    restoreState(state);
    return opc;
  }

  Result<DialectType, ParseError> peekExpectType() {
    auto state = getState();
    DYNO_EXPECT(type, popExpectType());
    restoreState(state);
    return type;
  }

private:
  Optional<DialectID, DialectID::invalid> tryPopDialect() {
    Token ident = Peek();
    if (!isIdentLike(ident))
      return nullopt;
    auto &entry = dialectLUT.find(ident.ident.idx);
    if (!entry)
      return nullopt;
    Pop();
    return DialectID{entry.value()};
  }

  template <typename T> Optional<T> tryPopQualified() {
    auto state = getState();
    auto dialect = tryPopDialect();
    if (!dialect)
      return nullopt;
    if (!popIf(op_dot)) {
      restoreState(state);
      return nullopt;
    }
    Token ident = Peek();
    auto &resolver = dialectResolvers.getVal<SymbolResolver<T>>(dialect->num);
    auto entry =
        isIdentLike(ident) ? resolver.resolve(ident.ident.idx) : nullopt;
    if (!entry) {
      restoreState(state);
      return nullopt;
    }
    Pop();
    return *entry;
  }

  template <typename T>
  Result<T, ParseError> popExpectSymbol(SymbolResolver<T> &generic,
                                        const char *error) {
    if (auto qualified = tryPopQualified<T>())
      return *qualified;
    Token ident = Peek();
    auto entry =
        isIdentLike(ident) ? generic.resolve(ident.ident.idx) : nullopt;
    if (!entry)
      return {makeErrorOnPeekToken(error)};
    if (entry->getDialectID() == DialectID::invalid())
      return {
          makeErrorOnPeekToken("ambiguous name, qualify it with a dialect")};
    Pop();
    return *entry;
  }
};

template <typename T>
inline void SymbolResolver<T>::registerOpcodes(DynoLexer &lexer,
                                               DialectID dialectID) {
  auto dialectIdx = dialectID.num;
  auto opcodes = lexer.infos.opcodeInfoArr[dialectIdx];
  for (auto [opcodeIdx, opcode] : Range{opcodes}.enumerate()) {
    auto identIdx = lexer.GetIdentIdx(opcode.name);
    auto &entry = lut.find(identIdx);
    if (entry) {
      entry = DialectOpcode{DialectID::invalid(), OpcodeID::invalid() - 1};
    } else {
      entry = DialectOpcode{DialectID::num_t(dialectIdx),
                            OpcodeID::num_t(opcodeIdx)};
    }
  }
}

template <typename T>
inline void SymbolResolver<T>::registerTypes(DynoLexer &lexer, TyID dialectID) {
  auto dialectIdx = dialectID.num;
  auto types = lexer.infos.typeInfoArr[dialectIdx];
  for (auto [typeIdx, type] : Range{types}.enumerate()) {
    TyID tyId{TyID::num_t(typeIdx | (type.isDefUse() ? TY_DEF_USE_START : 0))};

    auto identIdx = lexer.GetIdentIdx(type.name);
    auto &entry = lut.find(identIdx);
    if (entry) {
      entry = DialectType{DialectID::invalid(), TyID::invalid() - 1};
    } else {
      entry = DialectType{DialectID::num_t(dialectIdx), tyId};
    }
  }
}
}; // namespace dyno
