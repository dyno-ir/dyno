#pragma once

#include "dsl/IDs.h"
#include "dyno/CFG.h"
#include "dyno/Constant.h"
#include "dyno/RefUnion.h"
#include "op/StringObj.h"
#include "support/Utility.h"
#include <dyno/Instr.h>
#include <dyno/InstrMixin.h>
#include <dyno/Obj.h>
#include <utility>

namespace dyno {

class DSLTy {
public:
  InstrDefUse defUse;
  DSLTy(DynObjRef) {}
  DSLTy(DynObjRef, FatObjRef<DSLTy>) {}
};

class DSLTyRef : public FatObjRef<DSLTy>, public InstrDefUseMixin<DSLTyRef> {
public:
  using FatObjRef::FatObjRef;
  DSLTyRef(FatObjRef<DSLTy> ref) : FatObjRef(ref) {}

  auto getDefI() { return getDef().instr(); }
};

template <> struct ObjTraits<DSLTy> {
  static constexpr DialectType ty{DSL_TY};
  using FatRefT = DSLTyRef;
};

class DSLIntRef : public FatDynObjRef<> {
public:
  using FatDynObjRef::FatDynObjRef;

  explicit constexpr DSLIntRef(uint32_t numBits, bool isSigned = true)
      : FatDynObjRef(DynObjRef(DIALECT_DSL,
                               isSigned ? DSL_INT.type : DSL_UINT.type,
                               ObjID(numBits), 0),
                     nullptr) {}

  static bool is_impl(DynObjRef ref) {
    return ref.getType() == DSL_INT || ref.getType() == DSL_UINT;
  }

  uint32_t getNumBits() const { return getObjID().num; }
  bool isSigned() const { return getType() == DSL_INT; }
};

class DSLTyVar {};

class DSLTyVarRef : public FatObjRef<DSLTyVar> {
public:
  using FatObjRef::FatObjRef;
  explicit constexpr DSLTyVarRef(ObjID id)
      : FatObjRef(id, static_cast<DSLTyVar *>(nullptr)) {}
};

template <> struct ObjTraits<DSLTyVar> {
  static constexpr DialectType ty{DSL_TYVAR};
  using FatRefT = DSLTyVarRef;
};

template <DSLTyID Id> class DSLSingleton {};

template <DSLTyID Id>
class DSLSingletonRef : public FatObjRef<DSLSingleton<Id>> {
public:
  constexpr DSLSingletonRef()
      : FatObjRef<DSLSingleton<Id>>(ObjID(0),
                                    static_cast<DSLSingleton<Id> *>(nullptr)) {}
};

template <DSLTyID Id> struct ObjTraits<DSLSingleton<Id>> {
  static constexpr DialectType ty{DSLType{uint8_t(Id)}};
  using FatRefT = DSLSingletonRef<Id>;
};

using DSLUnitRef = DSLSingletonRef<DSLTyID::DSL_UNIT>;
using DSLBoolRef = DSLSingletonRef<DSLTyID::DSL_BOOL>;
using DSLStringRef = DSLSingletonRef<DSLTyID::DSL_STRING>;
using DSLTypenameRef = DSLSingletonRef<DSLTyID::DSL_TYPENAME>;
inline constexpr DSLUnitRef dsl_unit;
inline constexpr DSLBoolRef dsl_bool;
inline constexpr DSLStringRef dsl_string;
inline constexpr DSLTypenameRef dsl_typename;

enum class DSLBuiltinTyKind { IRRef, IROpcode, IRUpdate, IRPattern };

class DSLBuiltinTy {};

class DSLBuiltinTyRef : public FatObjRef<DSLBuiltinTy> {
public:
  using FatObjRef::FatObjRef;
  explicit constexpr DSLBuiltinTyRef(DSLBuiltinTyKind kind)
      : FatObjRef(ObjID(unsigned(kind)), static_cast<DSLBuiltinTy *>(nullptr)) {
  }

  DSLBuiltinTyKind getKind() const { return DSLBuiltinTyKind(getObjID().num); }
  StringRef getName() const {
    constexpr StringRef names[] = {"ir_ref", "ir_opcode", "ir_update",
                                   "ir_pattern"};
    return names[getObjID().num];
  }
};

template <> struct ObjTraits<DSLBuiltinTy> {
  static constexpr DialectType ty{DSL_BUILTIN_TY};
  using FatRefT = DSLBuiltinTyRef;
};

inline constexpr DSLBuiltinTyRef dsl_ir_ref_ty{DSLBuiltinTyKind::IRRef};
inline constexpr DSLBuiltinTyRef dsl_ir_opcode_ty{DSLBuiltinTyKind::IROpcode};
inline constexpr DSLBuiltinTyRef dsl_ir_update_ty{DSLBuiltinTyKind::IRUpdate};
inline constexpr DSLBuiltinTyRef dsl_ir_pattern_ty{DSLBuiltinTyKind::IRPattern};

class DSLIROpc {};

class DSLIROpcRef : public FatObjRef<DSLIROpc> {
public:
  using FatObjRef::FatObjRef;
  explicit constexpr DSLIROpcRef(DialectOpcode opc)
      : FatObjRef(ObjID(opc.raw()), static_cast<DSLIROpc *>(nullptr)) {}

  DialectOpcode getOpc() const {
    return DialectOpcode::fromRaw(getObjID().num);
  }
};

template <> struct ObjTraits<DSLIROpc> {
  static constexpr DialectType ty{DSL_IROPC};
  using FatRefT = DSLIROpcRef;
};

class DSLIRTy {};

class DSLIRTyRef : public FatObjRef<DSLIRTy> {
public:
  using FatObjRef::FatObjRef;
  explicit constexpr DSLIRTyRef(DialectType type)
      : FatObjRef(ObjID(type.raw()), static_cast<DSLIRTy *>(nullptr)) {}

  DialectType getTy() const { return DialectType::fromRaw(getObjID().num); }
};

template <> struct ObjTraits<DSLIRTy> {
  static constexpr DialectType ty{DSL_IRTY};
  using FatRefT = DSLIRTyRef;
};

class DSLTypeRef : public FatRefUnion<DSLTyRef, DSLTyVarRef, DSLIntRef,
                                      DSLUnitRef, DSLBoolRef, DSLStringRef,
                                      DSLTypenameRef, DSLBuiltinTyRef> {
public:
  using FatRefUnion::FatRefUnion;
  using FatRefUnion::operator=;

  template <typename T = InstrRef> T getTypeI() const {
    if (auto ref = dyn_as<DSLTyRef>())
      return ref.getDefI().template dyn_as<T>();
    return nullref;
  }
};

class DSLVal {
public:
  InstrDefUse defUse;
  DSLTypeRef ty = nullref;
  DSLVal(DynObjRef) {}
  DSLVal(DynObjRef, FatObjRef<DSLVal>) {}

  DSLTypeRef getTy() { return ty; }
};

class DSLValRef : public FatObjRef<DSLVal>, public InstrDefUseMixin<DSLValRef> {
public:
  using FatObjRef::FatObjRef;

  auto getDefI() { return getDef().instr(); }
};

template <> struct ObjTraits<DSLVal> {
  static constexpr DialectType ty{DSL_VAL};
  using FatRefT = DSLValRef;
};

enum class DSLBuiltinKind { Int, Uint, Typeof };

class DSLBuiltin {};

class DSLBuiltinRef : public FatObjRef<DSLBuiltin> {
public:
  using FatObjRef::FatObjRef;
  explicit constexpr DSLBuiltinRef(DSLBuiltinKind kind)
      : FatObjRef(ObjID(unsigned(kind)), static_cast<DSLBuiltin *>(nullptr)) {}

  DSLBuiltinKind getKind() const { return DSLBuiltinKind(getObjID().num); }
  StringRef getName() const {
    switch (getKind()) {
    case DSLBuiltinKind::Int:
      return "int";
    case DSLBuiltinKind::Uint:
      return "uint";
    case DSLBuiltinKind::Typeof:
      return "typeof";
    }
    dyno_unreachable("");
  }
};

template <> struct ObjTraits<DSLBuiltin> {
  static constexpr DialectType ty{DSL_BUILTIN};
  using FatRefT = DSLBuiltinRef;
};

inline constexpr DSLBuiltinRef dsl_int_ctor{DSLBuiltinKind::Int};
inline constexpr DSLBuiltinRef dsl_uint_ctor{DSLBuiltinKind::Uint};
inline constexpr DSLBuiltinRef dsl_typeof{DSLBuiltinKind::Typeof};

class DSLValue
    : public FatRefUnion<DSLValRef, DSLTypeRef, DSLBuiltinRef, ConstantRef,
                         BlockRef, StringObjRef, DSLIROpcRef, DSLIRTyRef> {
public:
  using FatRefUnion::FatRefUnion;
  using FatRefUnion::operator=;

  template <typename T = InstrRef> T getDefI() const {
    if (auto ref = dyn_as<DSLValRef>())
      return ref.getDefI().template dyn_as<T>();
    return nullref;
  }
};

} // namespace dyno
