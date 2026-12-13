#pragma once

#include "dyno/DialectInfo.h"
#include "dyno/IDImpl.h"
#include "dyno/Opcode.h"
namespace dyno {

using TypeDialectType = SpecificDialectType<DialectID{DIALECT_TYPE}>;
using TypeDialectOpcode = SpecificDialectOpcode<DialectID{DIALECT_TYPE}>;

// clang-format off
#define TYPES(x) \
  x("generic",      TYPE_GENERIC, 0, false) \
  x("base",         TYPE_BASE,    1, false) \
  x("struct",       TYPE_STRUCT,  2, true) \
  x("enum",         TYPE_ENUM,    3, true) \
  x("array",        TYPE_ARRAY,   4, false)
// clang-format on

#define ENUM_EXPAND(name, ident, idx, introduce) ident = idx,

enum class TypeDialTyID : uint8_t { TYPES(ENUM_EXPAND) };
#undef ENUM_EXPAND

#define CEXPR_EXPAND(name, ident, idx, introduce)                              \
  constexpr TypeDialectType ident{uint8_t(TypeDialTyID::ident)};
TYPES(CEXPR_EXPAND)
#undef CEXPR_EXPAND

// in general to define dialect/type/opcode info specialize this struct or void
// registerDialect<>
template <> struct DialectTraits<DIALECT_TYPE> {
  constexpr static DialectInfo info{"type"};
  constexpr static TyInfo tyInfo[] = {
#define TYINFO_EXPAND(name, ident, idx, introduce)                             \
  {name, !!((idx) & TY_DEF_USE_START), introduce, /*defUseAgnostic=*/true},
      TYPES(TYINFO_EXPAND)
#undef TYINFO_EXPAND
  };
  constexpr static std::array<OpcodeInfo, 0> opcInfo = {};
};
#undef TYPES
}; // namespace dyno
