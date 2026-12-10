#pragma once

#include "dsl/DSLBuilder.h"
#include "dsl/DSLInstr.h"
#include "dsl/DSLResult.h"
#include "dyno/ObjMap.h"
#include "support/DenseMap.h"
#include "support/UnionFind.h"
#include <optional>

namespace dyno {

class DSLPrinter;

class DSLTypeAnalysis {
public:
  struct TyVarState {
    unsigned level;
    bool typeParam = false;
    DSLTypeRef binding = nullref;

    bool isGeneralized() const { return binding.is<DSLTyVarRef>(); }
    void generalize(DSLTyVarRef ref) { binding = ref; }
  };

  struct Change {
    DSLTyVarRef parent;
    DSLTyVarRef child = nullref;
  };

  using Substitution = SmallDenseMap<ObjRef<DSLTyVar>, DSLTypeRef, 8>;

private:
  Context &ctx;
  BuilderStack<DSLBuilder> &build;
  template <typename T> using TyVarMap = ObjMapVec<DSLTyVar, T>;
  UnionFind<ObjRef<DSLTyVar>, TyVarMap> tyVarEquality;
  TyVarMap<std::optional<TyVarState>> vars;
  DSLTyRef typeofTy = nullref;

  SmallVec<DSLTyVarRef, 8> collectFreeVars(ArrayRef<DSLTypeRef> roots);
  ElabResult bind(DSLTyVarRef var, DSLTypeRef type);

public:
  SmallVec<Change, 8> changes;

  DSLTypeAnalysis(Context &ctx, BuilderStack<DSLBuilder> &build)
      : ctx(ctx), build(build) {}

  void reset();
  DSLTyVarRef createTyVar(unsigned level, bool typeParam = false);
  TyVarState &state(DSLTyVarRef ref);
  DSLTypeRef resolve(DSLTypeRef type);
  ElabResult unify(DSLTypeRef lhs, DSLTypeRef rhs);
  SmallVec<DSLTyVarRef, 8> collectGeneralizableVars(ArrayRef<DSLTypeRef> roots,
                                                    unsigned level);
  ElabResult normalize(DSLTypeRef type);
  Result<DSLTypeRef, ElabError> typeOf(DSLValue value);
  bool isLosslessConversion(DSLTypeRef source, DSLTypeRef target,
                            ConstantRef knownValue = nullref);
  DSLTypeRef commonIntTy(DSLTypeRef lhs, DSLTypeRef rhs);

  DSLTypeRef copyType(DSLTypeRef root, const Substitution &substitution);
  void printType(DSLPrinter &printer, DSLTypeRef type);
};

} // namespace dyno
