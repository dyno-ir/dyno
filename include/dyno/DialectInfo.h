#pragma once
#include "Interface.h"
#include "Obj.h"
#include "support/Bits.h"
#include "support/MacroUtil.h"
#include <cstdint>
#include <string_view>

namespace dyno {

#define ADD_OP(x) x##_ENUM,
#include "DialectIDs.inc"
#undef ADD_OP

constexpr size_t NUM_DIALECTS = NUM_DIALECTS_ENUM;

#define HEADER
#define FOOTER
#define LAST
#define ADD_OP(x) constexpr DialectID x{x##_ENUM};
#include "DialectIDs.inc"
#undef ADD_OP
#undef HEADER
#undef FOOTER
#undef LAST

static constexpr size_t MAX_NUM_DIALECTS = 256;

struct DialectInfo {
  std::string_view name;
};

struct TyInfo {
  std::string_view name;
  uint64_t flags = 0;

#define FLAGS(x) x(isDefUse) x(printIntroduceUses) x(printDefUseAgnostic)
private:
  enum {
#define ENUM_ELEM(nm) flag_##nm,
    FLAGS(ENUM_ELEM)
#undef ENUM_ELEM
  };
public:
#define ACCESSOR(nm)                                                           \
  constexpr auto nm() { return BitField<uint64_t, 1, flag_##nm>{flags}; }      \
  constexpr auto nm() const {                                                  \
    return BitField<const uint64_t, 1, flag_##nm>{flags};                      \
  }
  FLAGS(ACCESSOR)
#undef ACCESSOR

#define PARAM(nm) , bool nm = false
  constexpr TyInfo(std::string_view name FLAGS(PARAM)) : name(name) {
#undef PARAM
#define INIT(nm) this->nm() = nm;
    FLAGS(INIT)
#undef INIT
  }
#undef FLAGS
};

struct OpcodeFlagsConfig {
  bool noCSE;
};
struct OpcodeFlags {
  uint64_t raw{0};

  constexpr auto noCSE() { return BitField<uint64_t, 1, 1>{raw}; }
  constexpr auto noCSE() const { return BitField<const uint64_t, 1, 1>{raw}; }

  constexpr OpcodeFlags() = default;
  constexpr OpcodeFlags(OpcodeFlagsConfig cfg) { noCSE() = cfg.noCSE; }
};

struct OpcodeInfo {
  std::string_view name;
  OpcodeFlags flags;

  constexpr OpcodeInfo() = default;
  constexpr OpcodeInfo(std::string_view name) : name(name) {}
  constexpr OpcodeInfo(std::string_view name, OpcodeFlags flags)
      : name(name), flags(flags) {}
};

#define _DYNO_OPCODE_INFO_1(x) {#x},
#define _DYNO_OPCODE_INFO_2(x, flags) {#x, {flags}},
#define DYNO_OPCODE_INFO(...) DYNO_VA_MACRO(_DYNO_OPCODE_INFO, __VA_ARGS__)

template <uint8_t> struct DialectTraits {
  constexpr static DialectInfo info = DialectInfo{"INVALID"};
};

template <> struct InterfaceTraits<DialectInfo> {
  static const DialectInfo *dispatch1(DynObjRef ref,
                                      const DialectInfo **interfaces) {
    return interfaces[ref.getDialectID()];
  }
  static const DialectInfo &dispatch2(DynObjRef ref,
                                      const DialectInfo *interface) {
    return *interface;
  }
  static const unsigned ID = ~0;
};

template <> struct InterfaceTraits<TyInfo> {
  static const ArrayRef<TyInfo> dispatch1(DialectType type,
                                          ArrayRef<TyInfo> *interfaces) {
    return interfaces[type.getDialectID()];
  }
  static const TyInfo &dispatch2(DialectType type, ArrayRef<TyInfo> interface) {
    return interface[type.getMaskedTypeID()];
  }
  static const ArrayRef<TyInfo> dispatch1(DynObjRef ref,
                                          ArrayRef<TyInfo> *interfaces) {
    return dispatch1(ref.getType(), interfaces);
  }
  static const TyInfo &dispatch2(DynObjRef ref, ArrayRef<TyInfo> interface) {
    return dispatch2(ref.getType(), interface);
  }
};

// specialize this for more sophisticated initialization.
class Context;
template <DialectID dialect>
constexpr inline void registerDialect(Context *,
                                      const DialectInfo **dialectInfos,
                                      ArrayRef<TyInfo> *typeInfos,
                                      ArrayRef<OpcodeInfo> *opcodeInfos) {
  dialectInfos[dialect.num] = &DialectTraits<dialect>::info;
  typeInfos[dialect.num] = DialectTraits<dialect>::tyInfo;
  opcodeInfos[dialect.num] = DialectTraits<dialect>::opcInfo;
}

struct DialectInfos {
  std::array<const DialectInfo *, MAX_NUM_DIALECTS> dialectInfoArr = {};
  std::array<ArrayRef<TyInfo>, MAX_NUM_DIALECTS> typeInfoArr = {};
  std::array<ArrayRef<OpcodeInfo>, MAX_NUM_DIALECTS> opcodeInfoArr = {};
};

template <DialectID... Dialects> struct AutoDialectInfos {
  DialectInfos infos;

  constexpr void registerDialects() {
    ((registerDialect<Dialects>(nullptr, infos.dialectInfoArr.data(),
                                infos.typeInfoArr.data(),
                                infos.opcodeInfoArr.data())),
     ...);
  }

  constexpr AutoDialectInfos() { registerDialects(); }
};

} // namespace dyno
