#pragma once

#include "dyno/DialectInfo.h"
#include "dyno/IDImpl.h"
#include "dyno/Opcode.h"
#include "dyno/Type.h"
#include <cstdint>

namespace dyno {
using DMTType = SpecificDialectType<DialectID{DIALECT_DYNOMITE}>;
using DMTOpcode = SpecificDialectOpcode<DialectID{DIALECT_DYNOMITE}>;

// clang-format off
#define DMT_TYPES(x) \
  x("clause",    DMT_SAT_CLAUSE, 0) \
  x("satvar",    DMT_SAT_VAR,    1) \
  x("inv",       DMT_INV,        2)

#define DMT_OPCODES(x) \
  x(SAT_DEF) \
  x(VAR_DEF) \
  x(CLAUSE_DEF) \
  x(ASSERT_SAT) \
  x(ASSERT_UNSAT) \
  x(IMPLIES) \
  x(CARDINALITY) \
  x(SEQ_COUNTER) \
  x(UNARY_COUNTER)
// clang-format on

#define ENUM_EXPAND(name, ident, idx) ident = idx,
enum class DMTTyID : uint8_t { DMT_TYPES(ENUM_EXPAND) };
#undef ENUM_EXPAND

#define CEXPR_EXPAND(name, ident, idx)                                         \
  constexpr DMTType ident{uint8_t(DMTTyID::ident)};
DMT_TYPES(CEXPR_EXPAND)
#undef CEXPR_EXPAND

#define ENUM_EXPAND(x) DMT_##x,
enum class DMTOpcID : uint16_t { DMT_OPCODES(ENUM_EXPAND) };
#undef ENUM_EXPAND

#define CEXPR_EXPAND(x)                                                        \
  constexpr DMTOpcode DMT_##x{uint16_t(DMTOpcID::DMT_##x)};
DMT_OPCODES(CEXPR_EXPAND)
#undef CEXPR_EXPAND

template <> struct DialectTraits<DIALECT_DYNOMITE> {
  constexpr static DialectInfo info{"dmt"};
  constexpr static TyInfo tyInfo[] = {
#define TYINFO_EXPAND(name, ident, idx)                                        \
  {name, !!((idx) & TY_DEF_USE_START), !!((idx) & TY_DEF_USE_START)},
      DMT_TYPES(TYINFO_EXPAND)
#undef TYINFO_EXPAND
  };
  constexpr static OpcodeInfo opcInfo[] = {
#define OPCINFO_EXPAND(x) {#x},
      DMT_OPCODES(OPCINFO_EXPAND)
#undef OPCINFO_EXPAND
  };
};

#undef DMT_TYPES
#undef DMT_OPCODES

} // namespace dyno
