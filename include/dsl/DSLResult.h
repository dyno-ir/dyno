#pragma once

#include "dsl/DSLValue.h"
#include "support/Result.h"

namespace dyno {

struct ElabError {
  enum class Kind {
    Blocked,
    InvalidType,
    UnsupportedInstruction,
    TypeMismatch,
    InfiniteType,
    GeneralizedVariable,
    UnresolvedType,
    UnresolvedWork,
    UnknownName,
    DuplicateName,
    InvalidBinding,
    NotCallable,
    UnsupportedOperator,
    UnknownMember,
    InvalidInitializer,
    NotCompileTime,
    EvaluationLimit,
    UnresolvedFunction,
    InvalidIRPattern,
    AlternativeCaptures,
    OpcReference,
    EmptyPattern,
    InvalidEmitDefs
  };

  Kind kind;
  InstrRef origin = nullref;
  DSLTypeRef lhs = nullref;
  DSLTypeRef rhs = nullref;
  StringObjRef member = nullref;
  SmallVec<InstrRef, 2> related = {};
};

using ElabResult = Result<void, ElabError>;

template <typename T>
Result<T, ElabError> withOrigin(Result<T, ElabError> result, InstrRef origin) {
  if (!result && !result.error().origin)
    result.error().origin = origin;
  return result;
}

} // namespace dyno
