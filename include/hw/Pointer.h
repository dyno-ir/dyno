#pragma once

#include "dyno/Constant.h"
#include "dyno/Instr.h"
#include "dyno/InstrMixin.h"
#include "dyno/RefUnion.h"
#include "hw/IDs.h"
namespace dyno {
class HWPtr {
public:
  InstrDefUse defUse;

  HWPtr(DynObjRef) {}
  HWPtr(DynObjRef, FatObjRef<HWPtr>) {}
};
class HWPtrRef : public FatObjRef<HWPtr>, public InstrDefUseMixin<HWPtrRef> {
  using FatObjRef::FatObjRef;
  HWPtrRef(FatObjRef ref) : FatObjRef(ref) {}
};

template <> struct ObjTraits<HWPtr> {
  using FatRefT = HWPtrRef;
  static constexpr DialectType ty{HW_PTR};
};

using HWAddress = FatRefUnion<HWPtrRef, ConstantRef>;

}; // namespace dyno
