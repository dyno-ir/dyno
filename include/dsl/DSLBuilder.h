#pragma once

#include "dsl/DSLContext.h"
#include "dsl/DSLValue.h"
#include "dsl/IDs.h"
#include "op/OpBuilder.h"

namespace dyno {
class DSLBuilder : public OpBuilder<DSLVal, DSLValue> {
public:
  using OpBuilder::OpBuilder;

  InstrRef buildOp(DialectOpcode opc, DSLValRef res,
                   ArrayRef<DSLValue> others) {
    return buildInstrRaw(opc, ArrayRef{res}, others).instr();
  }

  InstrRef buildOp(DialectOpcode opc, ArrayRef<DSLValue> others) {
    auto res = ctx.getStore<DSLVal>().create();
    return buildOp(opc, res, others);
  }

  DSLTyRef buildTypeExpr(DialectOpcode opc, ArrayRef<DSLValue> operands) {
    auto type = ctx.getStore<DSLTy>().create();
    buildInstrRaw(opc, ArrayRef{type}, operands);
    return type;
  }

  DSLTyRef buildType(DialectOpcode opc, ArrayRef<DSLTypeRef> operands) {
    auto type = ctx.getStore<DSLTy>().create();
    buildInstrRaw(opc, ArrayRef{type}, operands);
    return type;
  }

  DSLTyRef buildScheme(DSLTypeRef body, ArrayRef<DSLTyVarRef> params) {
    SmallVec<DSLValue, 4> operands{body};
    for (auto param : params)
      operands.push_back(param);
    return buildTypeExpr(DSL_SCHEME, operands);
  }

  InstrRef buildSchemeApply(DSLValRef result, DSLValue generic,
                            ArrayRef<DSLTypeRef> args) {
    SmallVec<DSLValue, 4> operands{generic};
    for (auto arg : args)
      operands.push_back(arg);
    return buildOp(DSL_SCHEME_APPLY, result, operands);
  }

  InstrRef buildConvert(DSLValRef result, DSLValue value, DSLTypeRef source,
                        DSLTypeRef target) {
    return buildOp(DSL_CONVERT, result, {value, source, target});
  }

  InstrRef buildParam(DSLValue pattern) { return buildOp(OP_PARAM, {pattern}); }

  InstrRef buildBodyOp(DialectOpcode opc, BlockRef body,
                       ArrayRef<DSLValue> others = {}) {
    auto res = ctx.getStore<DSLVal>().create();
    return buildInstrRaw(opc, ArrayRef<DSLValue>{res, body}, others).instr();
  }

  InstrRef buildReturn(DSLValue value) {
    return buildInstrRaw(OP_RETURN, ArrayRef<DSLValue>{}, ArrayRef{value})
        .instr();
  }

  InstrRef buildIntLit(ConstantRef constant, bool isSigned) {
    return buildOp(DSL_INT_LIT, {constant, ConstantRef::fromBool(isSigned)});
  }

  DSLTyRef buildStructType(BlockRef blk) {
    auto type = ctx.getStore<DSLTy>().create();
    buildInstrRaw(DSL_STRUCT, ArrayRef<DSLValue>{type, blk},
                  ArrayRef<DSLValue>{});
    return type;
  }
};
} // namespace dyno
