#pragma once

#include "dsl/DSLTypeAnalysis.h"
#include "support/DenseMap.h"
#include "support/Result.h"
#include "support/TempBind.h"
#include <optional>

namespace dyno {

class ElaboratePass;

class DSLEval {
  friend class RAIIToken<DSLEval>;
  using Substitution = DSLTypeAnalysis::Substitution;
  struct Binding {
    unsigned parent;
    DSLValue key;
    DSLValue value;
    unsigned next = 0;
    std::optional<Substitution> types = {};
  };

  ElaboratePass &pass;
  DSLTypeAnalysis &typeAnalysis;
  SmallVec<Binding, 32> bindings;
  SmallDenseMap<Tuple<DynObjRef, uint64_t>, unsigned, 32> bindingIDs;
  SmallDenseMap<Tuple<ObjRef<DSLVal>, unsigned>, DSLValue, 64> cache;
  SmallVec<unsigned, 8> scopes;
  unsigned budget = 0;

  unsigned bind(unsigned parent, DSLValue key, DSLValue value);
  RAIIToken<DSLEval> push(unsigned scope);
  void unbind() { scopes.pop_back(); }
  bool isLocal(InstrRef instr);
  DSLTypeRef applyTypes(DSLTypeRef type);
  Result<DSLValue, ElabError> evaluateImpl(DSLValue value);
  Result<DSLValue, ElabError> evaluateValue(DSLValRef value);
  Result<DSLTypeRef, ElabError> evaluateTypeImpl(DSLValue value);
  Result<DSLValue, ElabError> evaluateApply(DSLApplyInstrRef apply);
  Result<DSLValue, ElabError> evaluateOperator(DSLOperatorInstrRef op);

public:
  DSLEval(ElaboratePass &pass, DSLTypeAnalysis &typeAnalysis)
      : pass(pass), typeAnalysis(typeAnalysis) {
    clear();
  }
  void clear();
  Result<DSLValue, ElabError> evaluate(DSLValue value);
  Result<DSLTypeRef, ElabError> evaluateType(DSLValue value);
  ElabResult evaluateBindings(BlockRef block);
};

} // namespace dyno
