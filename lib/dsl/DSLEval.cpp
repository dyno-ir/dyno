#include "dsl/DSLEval.h"
#include "dsl/DSLInstr.h"
#include "dsl/passes/Elaborate.h"
#include "support/MacroUtil.h"

namespace dyno {

void DSLEval::clear() {
  bindings.clear();
  bindings.push_back({0, nullref, nullref});
  bindingIDs.clear();
  cache.clear();
  scopes.clear();
  scopes.push_back(0);
}

unsigned DSLEval::bind(unsigned parent, DSLValue key, DSLValue value) {
  unsigned &head = bindingIDs[mk_tuple(key.thin(), uint64_t(parent))];
  for (unsigned id = head; id; id = bindings[id].next)
    if (bindings[id].value == value)
      return id;
  bindings.push_back({parent, key, value, head});
  return head = bindings.size() - 1;
}

RAIIToken<DSLEval> DSLEval::push(unsigned scope) {
  scopes.push_back(scope);
  return RAIIToken{*this};
}

bool DSLEval::isLocal(InstrRef instr) {
  for (BlockRef block = pass.build.cfg[instr].blockRef(); block.def();
       block = pass.build.cfg[block.defI()].blockRef())
    if (block.defI().isOpc(DSL_FUNC))
      return true;
  return false;
}

DSLTypeRef DSLEval::applyTypes(DSLTypeRef type) {
  Binding &scope = bindings[scopes.back()];
  if (!scope.types) {
    Substitution substitution;
    for (unsigned id = scopes.back(); id; id = bindings[id].parent)
      if (auto var = bindings[id].key.dyn_as<DSLTyVarRef>();
          var && substitution.find(var) == substitution.end())
        substitution[var] = bindings[id].value.as<DSLTypeRef>();
    scope.types = std::move(substitution);
  }
  return typeAnalysis.copyType(type, *scope.types);
}

ElabResult DSLEval::evaluateBindings(BlockRef block) {
  for (auto instr : block) {
    auto binding = instr.dyn_as<DSLBindingInstrRef>();
    if (!binding || !binding.hasInitializer())
      continue;
    DSLValue initializer = binding.getInitializer();
    DYNO_EXPECT(type, typeAnalysis.typeOf(initializer));
    if (!type.is<DSLTypenameRef>())
      continue;
    InstrRef origin = instr;
    if (auto ref = initializer.dyn_as<DSLValRef>())
      origin = ref.getDefI();
    else if (auto ref = initializer.dyn_as<DSLTyRef>())
      origin = ref.getDefI();
    auto insertion = pass.build.changeInsertIt(origin);
    auto source = pass.autoDebugInfo->addWithToken(origin);
    DYNO_EXPECT(evaluated, withOrigin(evaluateType(initializer), origin));
    if (initializer.is<DSLValRef>())
      pass.replaceName(origin, evaluated);
  }
  return {};
}

Result<DSLTypeRef, ElabError> DSLEval::evaluateType(DSLValue value) {
  budget = 256;
  return evaluateTypeImpl(value);
}

Result<DSLTypeRef, ElabError> DSLEval::evaluateTypeImpl(DSLValue value) {
  if (!value.is<DSLTypeRef>()) {
    DYNO_EXPECT(type, typeAnalysis.typeOf(value));
    if (auto var = type.dyn_as<DSLTyVarRef>())
      return ElabError{ElabError::Kind::UnresolvedType, nullref, var};
    if (!type.is<DSLTypenameRef>())
      return ElabError{ElabError::Kind::InvalidType, nullref, type};
  }
  DYNO_EXPECT(result, evaluateImpl(value));
  auto target = result.dyn_as<DSLTypeRef>();
  if (!target)
    return ElabError{ElabError::Kind::InvalidType};
  return typeAnalysis.resolve(target);
}

Result<DSLValue, ElabError> DSLEval::evaluate(DSLValue value) {
  budget = 256;
  return evaluateImpl(value);
}

Result<DSLValue, ElabError> DSLEval::evaluateImpl(DSLValue value) {
  auto ref = value.dyn_as<DSLValRef>();
  auto key =
      mk_tuple(ref.thin(), ref && isLocal(ref.getDefI()) ? scopes.back() : 0u);
  if (ref)
    if (auto found = cache.find(key); found != cache.end())
      return found.val();
  if (BlockRef function = pass.findFunction(value);
      function && !pass.blocks[function]->published)
    return ElabError{ElabError::Kind::UnresolvedFunction, function.defI()};
  if (!budget)
    return ElabError{ElabError::Kind::EvaluationLimit};
  --budget;
  if (auto type = value.dyn_as<DSLTypeRef>()) {
    type = typeAnalysis.resolve(type);
    InstrRef instr = type.getTypeI();
    if (!instr || !instr.isOpc(DSL_FUNC, DSL_TUPLE))
      return DSLValue(applyTypes(type));
    SmallVec<DSLTypeRef, 4> types;
    bool changed = false;
    for (auto operand : instr.others()) {
      auto component = operand->as<DSLValue>();
      DYNO_EXPECT(evaluated, evaluateTypeImpl(component));
      changed |= evaluated != component;
      types.push_back(evaluated);
    }
    return changed
               ? DSLValue(pass.build.buildType(instr.getDialectOpcode(), types))
               : DSLValue(type);
  }
  if (!ref)
    return value;
  DYNO_EXPECT(result, evaluateValue(ref));
  if (auto type = result.dyn_as<DSLTypeRef>();
      !type || typeAnalysis.collectGeneralizableVars({type}, 0).empty())
    cache.insert(key, result);
  return result;
}

Result<DSLValue, ElabError> DSLEval::evaluateValue(DSLValRef ref) {
  InstrRef instr = ref.getDefI();
  if (instr.isOpc(OP_PARAM)) {
    for (unsigned id = scopes.back(); id; id = bindings[id].parent)
      if (bindings[id].key == DSLValue(ref))
        return bindings[id].value;
    BlockRef body = pass.build.cfg[instr].blockRef();
    if (typeAnalysis.resolve(ref->ty).is<DSLTypenameRef>())
      return DSLValue(typeAnalysis.resolve(pass.blocks[body]->typeParam));
  }
  if (auto convert = instr.dyn_as<DSLConvertInstrRef>()) {
    DYNO_EXPECT(input, evaluateImpl(convert.getValue()));
    auto integer = applyTypes(convert.getTargetTy()).dyn_as<DSLIntRef>();
    if (!integer)
      return input;
    auto constant = input.dyn_as<ConstantRef>();
    if (!constant)
      return ElabError{ElabError::Kind::NotCompileTime, instr};
    auto from = applyTypes(convert.getSourceTy()).dyn_as<DSLIntRef>();
    uint8_t extend =
        from && from.isSigned() ? constant.getExtendPatFromSignBit() : 0;
    auto result = BigInt(constant);
    BigInt::resizeOp(result, result, integer.getNumBits(), extend);
    return DSLValue(pass.ctx.getStore<Constant>().findOrInsert(result));
  }
  if (auto target = instr.dyn_as<DSLRefInstrRef>())
    return evaluateImpl(target.getTarget());
  if (auto literal = instr.dyn_as<DSLIntLitInstrRef>())
    return DSLValue(literal.getLiteral());
  if (auto literal = instr.dyn_as<DSLBoolLitInstrRef>())
    return DSLValue(literal.getLiteral());
  if (auto literal = instr.dyn_as<DSLStringLitInstrRef>())
    return DSLValue(literal.getLiteral());
  if (auto instance = instr.dyn_as<DSLSchemeApplyInstrRef>()) {
    DYNO_EXPECT(generic, evaluateImpl(instance.getGeneric()));
    return generic.is<DSLBuiltinRef>() ? generic : DSLValue(ref);
  }
  if (instr.isOpc(DSL_FUNC))
    return DSLValue(ref);
  if (auto binding = instr.dyn_as<DSLBindingInstrRef>()) {
    DSLTypeRef type = typeAnalysis.resolve(ref->ty);
    if (auto var = type.dyn_as<DSLTyVarRef>())
      return ElabError{ElabError::Kind::UnresolvedType, instr, var};
    if (!getFuncShape(type))
      return ElabError{ElabError::Kind::NotCompileTime, instr};
    return evaluateImpl(binding.getInitializer());
  }
  if (auto apply = instr.dyn_as<DSLApplyInstrRef>())
    return evaluateApply(apply);
  if (auto op = instr.dyn_as<DSLOperatorInstrRef>();
      op && (op.isShift() || op.isArithmetic() || op.isOrderedComparison()))
    return evaluateOperator(op);
  DSLTypeRef type = typeAnalysis.resolve(ref->ty);
  if (type.is<DSLTyVarRef>())
    return ElabError{ElabError::Kind::UnresolvedType, instr, type};
  return ElabError{ElabError::Kind::NotCompileTime, instr};
}

Result<DSLValue, ElabError> DSLEval::evaluateApply(DSLApplyInstrRef apply) {
  auto result = apply.getResult().as<DSLValRef>();
  DYNO_EXPECT(callee, evaluateImpl(apply.getCallee()));
  SmallVec<std::pair<DSLTyVarRef, DSLTypeRef>, 4> types;
  for (auto instance = callee.getDefI<DSLSchemeApplyInstrRef>(); instance;
       instance = callee.getDefI<DSLSchemeApplyInstrRef>()) {
    DYNO_EXPECT(genericTy, typeAnalysis.typeOf(instance.getGeneric()));
    auto scheme = genericTy.getTypeI<DSLSchemeInstrRef>();
    for (auto [param, arg] : scheme.getParams().zip(instance.getArgs()))
      types.push_back({param, applyTypes(arg)});
    DYNO_EXPECT(generic, evaluateImpl(instance.getGeneric()));
    callee = generic;
  }
  if (auto var = applyTypes(result->ty).dyn_as<DSLTyVarRef>())
    return ElabError{ElabError::Kind::UnresolvedType, apply, var};
  auto enter = [&](unsigned scope) {
    for (auto [param, type] : types)
      scope = bind(scope, param, type);
    return scope;
  };
  if (auto builtin = callee.dyn_as<DSLBuiltinRef>()) {
    if (builtin.getKind() == DSLBuiltinKind::Typeof) {
      auto scope = push(enter(scopes.back()));
      DYNO_EXPECT(argTy, typeAnalysis.typeOf(apply.getArg()));
      return DSLValue(applyTypes(argTy));
    }
    DYNO_EXPECT(width, withOrigin(evaluateImpl(apply.getArg()), apply));
    auto constant = width.dyn_as<ConstantRef>();
    auto number = constant ? constant.getLimitedVal() : std::nullopt;
    if (!number || !*number)
      return ElabError{ElabError::Kind::InvalidType, apply};
    return DSLValue(
        DSLIntRef(*number, builtin.getKind() == DSLBuiltinKind::Int));
  }
  DYNO_EXPECT(arg, evaluateImpl(apply.getArg()));
  auto function = callee.getDefI<DSLFuncInstrRef>();
  if (!function)
    return ElabError{ElabError::Kind::NotCompileTime, apply};
  BlockRef body = function.getBody();
  auto param = (*body.begin()).def()->as<DSLValRef>();
  unsigned parent = isLocal(function) ? scopes.back() : 0;
  auto scope = push(bind(enter(parent), param, arg));
  for (auto inner : body) {
    if (auto ret = inner.dyn_as<DSLReturnInstrRef>()) {
      DYNO_EXPECT(value, evaluateImpl(ret.getValue()));
      if (value.is<DSLValRef>())
        return ElabError{ElabError::Kind::NotCompileTime, inner};
      return value;
    }
    if (inner.isOpc(OP_YIELD))
      return ElabError{ElabError::Kind::UnresolvedType, inner,
                       typeAnalysis.resolve(result->ty)};
  }
  return ElabError{ElabError::Kind::NotCompileTime, apply};
}

Result<DSLValue, ElabError> DSLEval::evaluateOperator(DSLOperatorInstrRef op) {
  SmallVec<DSLTypeRef, 2> types;
  SmallVec<ConstantRef, 2> args;
  for (auto operand : op.others()) {
    auto value = operand->as<DSLValue>();
    DYNO_EXPECT(argTy, typeAnalysis.typeOf(value));
    DSLTypeRef type = applyTypes(argTy);
    if (auto var = type.dyn_as<DSLTyVarRef>())
      return ElabError{ElabError::Kind::UnresolvedType, op, var};
    DYNO_EXPECT(arg, evaluateImpl(value));
    auto constant = arg.dyn_as<ConstantRef>();
    if (!constant || constant.getIs4S())
      return ElabError{ElabError::Kind::NotCompileTime, op};
    types.push_back(type);
    args.push_back(constant);
  }
  DSLTypeRef type = types.front();
  if (!op.isShift() && types.size() == 2)
    type = typeAnalysis.commonIntTy(type, types[1]);
  auto integer = type.dyn_as<DSLIntRef>();
  if (!integer)
    return ElabError{ElabError::Kind::UnsupportedOperator, op, types.front()};
  auto widened = [&](unsigned i) {
    BigInt result;
    uint8_t extend = types[i].as<DSLIntRef>().isSigned()
                         ? args[i].getExtendPatFromSignBit()
                         : 0;
    BigInt::resizeOp(result, args[i], integer.getNumBits(), extend);
    return result;
  };
  BigInt x = widened(0);
  BigInt input = x;
  bool isSigned = integer.isSigned();
  auto compare = [&](BigInt::ICmpPred pred) {
    return DSLValue(ConstantRef::fromBool(BigInt::icmpOp(x, widened(1), pred)));
  };
  switch (*op.getDialectOpcode()) {
  case *DSL_LT:
    return compare(isSigned ? BigInt::ICMP_SLT : BigInt::ICMP_ULT);
  case *DSL_LE:
    return compare(isSigned ? BigInt::ICMP_SLE : BigInt::ICMP_ULE);
  case *DSL_GT:
    return compare(isSigned ? BigInt::ICMP_SGT : BigInt::ICMP_UGT);
  case *DSL_GE:
    return compare(isSigned ? BigInt::ICMP_SGE : BigInt::ICMP_UGE);
  case *DSL_SHL:
    BigInt::shlOp4S(x, input, args[1]);
    break;
  case *DSL_SHR:
    if (isSigned)
      BigInt::ashrOp4S(x, input, args[1]);
    else
      BigInt::lshrOp4S(x, input, args[1]);
    break;
  case *DSL_NEG:
    x = -x;
    break;
  case *DSL_ADD:
    x += widened(1);
    break;
  case *DSL_SUB:
    x -= widened(1);
    break;
  case *DSL_MUL:
    x = BigInt::mulOp4S(x, widened(1));
    break;
  default:
    dyno_unreachable("invalid compile-time operator");
  }
  BigInt::resizeOp(x, x, integer.getNumBits());
  return DSLValue(pass.ctx.getStore<Constant>().findOrInsert(x));
}

} // namespace dyno
