#pragma once

#include "dyno/DialectInfo.h"
#include "dyno/Obj.h"
#include "dyno/Opcode.h"
#include "dyno/Type.h"
#include <cstdint>

namespace dyno {
using LogicType = SpecificDialectType<DialectID{DIALECT_LOGIC}>;
using LogicOpcode = SpecificDialectOpcode<DialectID{DIALECT_LOGIC}>;

// clang-format off
#define TYPES(x) \
  x("graph", LOGIC_GRAPH, 0 | TY_DEF_USE_START, false) \
  x("bit",   LOGIC_BIT,   1 | TY_DEF_USE_START, false) \
  x("inv",   LOGIC_INV,   2,                    false) \
  x("true",  LOGIC_TRUE,  3,                    false) \
  x("false", LOGIC_FALSE, 4,                    false)
// clang-format on

#define ENUM_EXPAND(name, ident, idx, introduce) ident = idx,
enum class LogicTyID : uint8_t { TYPES(ENUM_EXPAND) };
#undef ENUM_EXPAND

#define CEXPR_EXPAND(name, ident, idx, introduce)                              \
  constexpr LogicType ident{uint8_t(LogicTyID::ident)};
TYPES(CEXPR_EXPAND)
#undef CEXPR_EXPAND

#define HEADER enum class LogicOpcID : uint16_t {
#define ADD_OP(x, ...) LOGIC_##x,
#include "LogicInstrs.inc"

#define HEADER
#define FOOTER
#define ADD_OP(x, ...)                                                         \
  constexpr LogicOpcode LOGIC_##x{uint16_t(LogicOpcID::LOGIC_##x)};
#include "LogicInstrs.inc"

template <> struct DialectTraits<DIALECT_LOGIC> {
  constexpr static DialectInfo info{"logic"};
  constexpr static TyInfo tyInfo[] = {
#define TYINFO_EXPAND(name, ident, idx, introduce)                             \
  {name, !!((idx) & TY_DEF_USE_START), introduce},
      TYPES(TYINFO_EXPAND)
#undef TYINFO_EXPAND
  };
  constexpr static OpcodeInfo opcInfo[] = {
#define HEADER
#define FOOTER
#define ADD_OP(...) DYNO_OPCODE_INFO(__VA_ARGS__)
#include "LogicInstrs.inc"
  };
};

#undef TYPES

} // namespace dyno
