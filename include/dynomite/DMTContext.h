#pragma once

#include "dyno/CFG.h"
#include "dyno/Context.h"
#include "dyno/IDObjStore.h"
#include "dyno/Obj.h"
#include "dynomite/IDs.h"
#include "dynomite/SAT.h"
#include "type/TypeInfo.h"

namespace dyno {

class SATVar {};

class SATVarRef : public FatObjRef<SATVar> {
public:
  using FatObjRef::FatObjRef;

  SATVarRef() = default;
  explicit SATVarRef(SATLit lit)
      : FatObjRef(ObjID(lit.raw()), static_cast<SATVar *>(nullptr)) {}

  SATLit getLit() const { return SATLit::fromRaw(getObjID().num); }
  bool isNegated() const { return getLit().isNegated(); }
  SATVarRef negated() const { return SATVarRef{getLit().negated()}; }
  SATVarRef nonNegated() const { return SATVarRef{getLit().nonNegated()}; }
};

template <> struct ObjTraits<SATVar> {
  static constexpr DialectType ty{DMT_SAT_VAR};
  using FatRefT = SATVarRef;
};

class SATVarStore {
  RemapStore<IDObjStore<SATVar>, 1, 0> store;

public:
  using value_type = SATVar;
  using FatRefT = SATVarRef;
  static constexpr DialectType ty{DMT_SAT_VAR};

  SATVarRef create() { return store.create(); }
  SATVarRef create(FatObjRef<SATVar> &&) { return create(); }

  SATVarRef resolve(ObjRef<SATVar> ref) {
    SATLit lit = SATLit::fromRaw(ref.getObjID().num);
    SATVarRef var =
        store.resolve(ObjRef<SATVar>{ObjID(lit.nonNegated().raw())});
    return lit.isNegated() ? var.negated() : var;
  }

  void destroy(SATVarRef var) { store.destroy(var.nonNegated()); }

  void reset() { store.reset(); }
};

class DMTDialectContext : public ContextMixin<DMTDialectContext> {
public:
  Tuple<SATClauseStore, SATVarStore> stores;
  BlockRef problems{nullref};

  static constexpr DialectID dialect{DIALECT_DYNOMITE};

  template <typename T> auto &getStore();
  template <> auto &getStore<SATClause>() { return stores.get<0>(); }
  template <> auto &getStore<SATVar>() { return stores.get<1>(); }
};

template <> struct DialectContext<DialectID{DIALECT_DYNOMITE}> {
  using t = DMTDialectContext;
};

template <>
void registerDialectPasses<DIALECT_DYNOMITE>(PassRegistry &passRegistry);

} // namespace dyno
