#pragma once

#include "dsl/DSLValue.h"
#include "op/IDs.h"
#include "support/Ranges.h"

namespace dyno {

class DSLInstrRef : public InstrRef {
public:
  using InstrRef::InstrRef;
  DSLInstrRef(InstrRef ref) : InstrRef(ref) {}

  OperandRef result() const { return def(); }
  DSLValue getResult() const { return result()->as<DSLValue>(); }
};

class DSLOperatorInstrRef
    : public OpcodeInstrRef<DSLInstrRef, DSL_ADD, DSL_SUB, DSL_NEG, DSL_MUL,
                            DSL_AND, DSL_OR, DSL_NOT, DSL_EQ, DSL_NE, DSL_SHL,
                            DSL_SHR, DSL_LT, DSL_LE, DSL_GT, DSL_GE> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;
  OperandRef rhs() const { return other(1); }
  bool isArithmetic() const {
    return isOpc(DSL_ADD, DSL_SUB, DSL_NEG, DSL_MUL);
  }
  bool isShift() const { return isOpc(DSL_SHL, DSL_SHR); }
  bool isOrderedComparison() const {
    return isOpc(DSL_LT, DSL_LE, DSL_GT, DSL_GE);
  }
  bool isEquality() const { return isOpc(DSL_EQ, DSL_NE); }
  bool returnsBool() const {
    return isOrderedComparison() || isEquality() || isOpc(DSL_NOT);
  }
};

class DSLBindingInstrRef
    : public OpcodeInstrRef<DSLInstrRef, DSL_LET, DSL_DEF> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;
  OperandRef pattern() const { return other(0); }
  DSLValue getPattern() const { return pattern()->as<DSLValue>(); }
  OperandRef initializer() const { return other(1); }
  DSLValue getInitializer() const { return initializer()->as<DSLValue>(); }
};

class DSLAnnotateInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_ANNOTATE> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;
  OperandRef expr() const { return other(0); }
  DSLValue getExpr() const { return expr()->as<DSLValue>(); }
  OperandRef tyExpr() const { return other(1); }
  DSLValue getTyExpr() const { return tyExpr()->as<DSLValue>(); }
};

class DSLConvertInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_CONVERT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;
  OperandRef value() const { return other(0); }
  DSLValue getValue() const { return value()->as<DSLValue>(); }
  OperandRef sourceTy() const { return other(1); }
  DSLTypeRef getSourceTy() const { return sourceTy()->as<DSLTypeRef>(); }
  OperandRef targetTy() const { return other(2); }
  DSLTypeRef getTargetTy() const { return targetTy()->as<DSLTypeRef>(); }
};

class DSLFuncInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_FUNC> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  // Value functions define a body; function types use (return, parameter).
  bool isTy() const { return def()->is<DSLTyRef>(); }
  OperandRef body() const { return def(1); }
  BlockRef getBody() const { return body()->as<BlockRef>(); }
  OperandRef retTy() const { return other(0); }
  DSLTypeRef getRetTy() const { return retTy()->as<DSLTypeRef>(); }
  OperandRef paramTy() const { return other(1); }
  DSLTypeRef getParamTy() const { return paramTy()->as<DSLTypeRef>(); }

  DSLBindingInstrRef findBinding() const {
    SmallVec<DSLValRef, 2> pending{getResult().as<DSLValRef>()};
    while (!pending.empty())
      for (auto use : pending.pop_back_val().uses()) {
        if (auto binding = use.instr().dyn_as<DSLBindingInstrRef>();
            binding && use == binding.initializer())
          return binding;
        if (auto annotation = use.instr().dyn_as<DSLAnnotateInstrRef>();
            annotation && use == annotation.expr())
          pending.push_back(annotation.getResult().as<DSLValRef>());
      }
    return nullref;
  }
};

class DSLApplyInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_APPLY> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef callee() const { return other(0); }
  DSLValue getCallee() const { return callee()->as<DSLValue>(); }
  OperandRef arg() const { return other(1); }
  DSLValue getArg() const { return arg()->as<DSLValue>(); }
};

class DSLIRMatchInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_IR_MATCH> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef body() const { return def(1); }
  BlockRef getBody() const { return body()->as<BlockRef>(); }
};

class DSLStructInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_STRUCT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef body() const { return def(1); }
  BlockRef getBody() const { return body()->as<BlockRef>(); }
};

class DSLTupleInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_TUPLE> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  unsigned getNumElements() const { return getNumOthers(); }
  OperandRef element(unsigned index) const { return other(index); }
  DSLTypeRef getElementTy(unsigned index) const {
    return element(index)->as<DSLTypeRef>();
  }
  auto elements() { return others(); }
  auto getElements() { return elements().as<DSLValue>(); }
};

class DSLAccessInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_ACCESS> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef base() const { return other(0); }
  DSLValue getBase() const { return base()->as<DSLValue>(); }
  OperandRef member() const { return other(1); }
  StringObjRef getMember() const { return member()->as<StringObjRef>(); }
};

class DSLInstanceInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_INSTANCE> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef ty() const { return other(0); }
  DSLValue getTy() const { return ty()->as<DSLValue>(); }
  OperandRef body() const { return def(1); }
  BlockRef getBody() const { return body()->as<BlockRef>(); }
};

class DSLStringLitInstrRef
    : public OpcodeInstrRef<DSLInstrRef, DSL_STRING_LIT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef literal() const { return other(0); }
  StringObjRef getLiteral() const { return literal()->as<StringObjRef>(); }
};

class DSLVarInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_VAR> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef name() const { return other(0); }
  StringObjRef getName() const { return name()->as<StringObjRef>(); }
};

class DSLRefInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_REF> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef target() const { return other(0); }
  DSLValue getTarget() const { return target()->as<DSLValue>(); }
};

class DSLIntLitInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_INT_LIT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef literal() const { return other(0); }
  ConstantRef getLiteral() const { return literal()->as<ConstantRef>(); }
  OperandRef signedFlag() const { return other(1); }
  bool isSigned() const {
    return signedFlag()->as<ConstantRef>().getExactVal() != 0;
  }
};

class DSLBoolLitInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_BOOL_LIT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef literal() const { return other(0); }
  ConstantRef getLiteral() const { return literal()->as<ConstantRef>(); }
};

class DSLSchemeInstrRef : public OpcodeInstrRef<DSLInstrRef, DSL_SCHEME> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef bodyTy() const { return other(0); }
  DSLTypeRef getBodyTy() const { return bodyTy()->as<DSLTypeRef>(); }
  auto params() { return others().subrange(1); }
  auto getParams() { return params().as<DSLTyVarRef>(); }
};

class DSLSchemeApplyInstrRef
    : public OpcodeInstrRef<DSLInstrRef, DSL_SCHEME_APPLY> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef generic() const { return other(0); }
  DSLValue getGeneric() const { return generic()->as<DSLValue>(); }
  auto args() { return others().subrange(1); }
  auto getArgs() { return args().as<DSLTypeRef>(); }
};

inline DSLFuncInstrRef getFuncShape(DSLTypeRef type) {
  if (auto scheme = type.getTypeI<DSLSchemeInstrRef>())
    type = scheme.getBodyTy();
  return type.getTypeI<DSLFuncInstrRef>();
}

class DSLParamInstrRef : public OpcodeInstrRef<DSLInstrRef, OP_PARAM> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef pattern() const { return other(0); }
  DSLValue getPattern() const { return pattern()->as<DSLValue>(); }
};

class DSLYieldInstrRef : public OpcodeInstrRef<InstrRef, OP_YIELD> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef value() const { return other(0); }
  DSLValue getValue() const { return value()->as<DSLValue>(); }
};

class DSLReturnInstrRef : public OpcodeInstrRef<InstrRef, OP_RETURN> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  OperandRef value() const { return other(0); }
  DSLValue getValue() const { return value()->as<DSLValue>(); }
};

} // namespace dyno
