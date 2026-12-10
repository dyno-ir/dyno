#include "dsl/DSLTypeAnalysis.h"
#include "dsl/DSLPrinter.h"
#include "support/MacroUtil.h"
#include <utility>

namespace dyno {

void DSLTypeAnalysis::reset() {
  typeofTy = nullref;
  changes.clear();
}

DSLTyVarRef DSLTypeAnalysis::createTyVar(unsigned level, bool typeParam) {
  DSLTyVarRef ref = ctx.getStore<DSLTyVar>().create();
  vars.get_ensure(ref).emplace(TyVarState{level, typeParam});
  return ref;
}

DSLTypeAnalysis::TyVarState &DSLTypeAnalysis::state(DSLTyVarRef ref) {
  return *vars[ref];
}

DSLTypeRef DSLTypeAnalysis::resolve(DSLTypeRef type) {
  while (auto ref = type.dyn_as<DSLTyVarRef>()) {
    ref = DSLTyVarRef(tyVarEquality.find(ref).getObjID());
    const TyVarState &entry = state(ref);
    if (!entry.binding || entry.isGeneralized())
      return DSLTypeRef(ref);
    type = entry.binding;
  }
  return type;
}

ElabResult DSLTypeAnalysis::bind(DSLTyVarRef var, DSLTypeRef type) {
  if (state(var).isGeneralized())
    return ElabError{ElabError::Kind::GeneralizedVariable, nullref, var, type};
  auto reachable = collectFreeVars({type});
  for (auto ref : reachable) {
    if (ref == var)
      return ElabError{ElabError::Kind::InfiniteType, nullref, var, type};
    if (state(ref).isGeneralized())
      return ElabError{ElabError::Kind::GeneralizedVariable, nullref, var, ref};
  }
  for (auto ref : reachable)
    state(ref).level = std::min(state(ref).level, state(var).level);
  if (auto other = type.dyn_as<DSLTyVarRef>()) {
    auto merge = tyVarEquality.unite(var, other);
    DSLTyVarRef parent(merge.parent.getObjID());
    DSLTyVarRef child(merge.child.getObjID());
    state(parent).level = std::min(state(parent).level, state(child).level);
    state(parent).typeParam |= state(child).typeParam;
    changes.push_back({parent, child});
    return {};
  }
  state(var).binding = type;
  changes.push_back({var});
  return {};
}

ElabResult DSLTypeAnalysis::unify(DSLTypeRef lhs, DSLTypeRef rhs) {
  lhs = resolve(lhs);
  rhs = resolve(rhs);
  if (lhs == rhs)
    return {};
  if (auto var = lhs.dyn_as<DSLTyVarRef>())
    return bind(var, rhs);
  if (auto var = rhs.dyn_as<DSLTyVarRef>())
    return bind(var, lhs);
  InstrRef a = lhs.getTypeI();
  InstrRef b = rhs.getTypeI();
  if (!a || !b || a.isOpc(DSL_STRUCT, DSL_ENUM, DSL_SCHEME) ||
      b.isOpc(DSL_STRUCT, DSL_ENUM, DSL_SCHEME) ||
      a.getDialectOpcode() != b.getDialectOpcode() ||
      a.getNumOthers() != b.getNumOthers())
    return ElabError{ElabError::Kind::TypeMismatch, nullref, lhs, rhs};
  for (auto [lhsOp, rhsOp] : a.others().zip(b.others()))
    DYNO_EXPECT(unify(lhsOp->as<DSLTypeRef>(), rhsOp->as<DSLTypeRef>()));
  return {};
}

SmallVec<DSLTyVarRef, 8>
DSLTypeAnalysis::collectFreeVars(ArrayRef<DSLTypeRef> roots) {
  SmallVec<DSLTyVarRef, 8> params;
  SmallVec<DSLTypeRef, 16> pending;
  pending.push_back_range(Range{roots});
  SmallDenseMap<ObjRef<DSLTy>, bool, 16> visited;
  while (!pending.empty()) {
    DSLTypeRef type = resolve(pending.pop_back_val());
    if (auto var = type.dyn_as<DSLTyVarRef>()) {
      if (Range{params}.find(var) == params.end())
        params.push_back(var);
      continue;
    }
    auto ref = type.dyn_as<DSLTyRef>();
    if (!ref)
      continue;
    InstrRef shape = ref.getDefI();
    if (shape.isOpc(DSL_STRUCT, DSL_ENUM, DSL_SCHEME) || visited[ref])
      continue;
    visited[ref] = true;
    for (auto operand : shape.others())
      if (auto child = operand->dyn_as<DSLTypeRef>())
        pending.push_back(child);
  }
  return params;
}

SmallVec<DSLTyVarRef, 8>
DSLTypeAnalysis::collectGeneralizableVars(ArrayRef<DSLTypeRef> roots,
                                          unsigned level) {
  SmallVec<DSLTyVarRef, 8> vars;
  for (auto var : collectFreeVars(roots))
    if (!state(var).isGeneralized() && state(var).level >= level)
      vars.push_back(var);
  return vars;
}

ElabResult DSLTypeAnalysis::normalize(DSLTypeRef type) {
  for (auto var : collectFreeVars({type}))
    if (!state(var).isGeneralized())
      return ElabError{ElabError::Kind::UnresolvedType, nullref, var};
  return {};
}

Result<DSLTypeRef, ElabError> DSLTypeAnalysis::typeOf(DSLValue value) {
  if (auto ref = value.dyn_as<DSLValRef>())
    return resolve(ref->ty);
  if (value.is<DSLUnitRef>())
    return DSLTypeRef(dsl_unit);
  if (value.is<DSLTypeRef>())
    return DSLTypeRef(dsl_typename);
  if (auto builtin = value.dyn_as<DSLBuiltinRef>()) {
    if (builtin.getKind() == DSLBuiltinKind::Typeof) {
      if (!typeofTy) {
        DSLTyVarRef param = createTyVar(0);
        DSLTyRef body = build.buildType(
            DSL_FUNC, ArrayRef<DSLTypeRef>{dsl_typename, param});
        typeofTy = build.buildScheme(body, ArrayRef<DSLTyVarRef>{param});
        state(param).generalize(param);
      }
      return DSLTypeRef(typeofTy);
    }
    return DSLTypeRef(build.buildType(
        DSL_FUNC, ArrayRef<DSLTypeRef>{dsl_typename, DSLIntRef(32, false)}));
  }
  return ElabError{ElabError::Kind::InvalidType};
}

DSLTypeRef DSLTypeAnalysis::commonIntTy(DSLTypeRef lhs, DSLTypeRef rhs) {
  if (!lhs.is<DSLIntRef>() || !rhs.is<DSLIntRef>())
    return nullref;
  if (isLosslessConversion(lhs, rhs))
    return rhs;
  return isLosslessConversion(rhs, lhs) ? lhs : DSLTypeRef(nullref);
}

bool DSLTypeAnalysis::isLosslessConversion(DSLTypeRef source, DSLTypeRef target,
                                           ConstantRef knownValue) {
  if (source.is<DSLBoolRef>())
    source = DSLIntRef(1, false);
  auto from = source.dyn_as<DSLIntRef>();
  auto to = target.dyn_as<DSLIntRef>();
  if (!from || !to)
    return false;
  bool mayBeNegative = from.isSigned();
  unsigned valueBits = from.getNumBits() - from.isSigned();
  if (knownValue && !knownValue.getIs4S() &&
      knownValue.getNumBits() == from.getNumBits()) {
    mayBeNegative = from.isSigned() && knownValue.getSignBit();
    unsigned redundant = BigInt::leadingBits4SExact(
        knownValue, mayBeNegative ? FourState::S1 : FourState::S0);
    valueBits = from.getNumBits() - redundant;
  }
  return (!mayBeNegative || to.isSigned()) &&
         valueBits <= to.getNumBits() - to.isSigned();
}

DSLTypeRef DSLTypeAnalysis::copyType(DSLTypeRef root,
                                     const Substitution &substitution) {
  SmallDenseMap<ObjRef<DSLTy>, DSLTypeRef, 8> copies;
  auto copy = [&](this auto &&self, DSLTypeRef type) -> DSLTypeRef {
    type = resolve(type);
    if (auto var = type.dyn_as<DSLTyVarRef>()) {
      auto replacement = substitution.find(var);
      return replacement != substitution.end() ? resolve(replacement.val())
                                               : type;
    }
    auto ref = type.dyn_as<DSLTyRef>();
    if (!ref || !ref.getDefI().isOpc(DSL_FUNC, DSL_TUPLE))
      return type;
    if (auto found = copies.find(ref); found != copies.end())
      return found.val();
    InstrRef instr = ref.getDefI();
    SmallVec<DSLTypeRef, 4> children;
    bool changed = false;
    for (auto operand : instr.others()) {
      auto child = operand->as<DSLTypeRef>();
      children.push_back(self(child));
      changed |= children.back() != child;
    }
    return copies[ref] = changed ? DSLTypeRef(build.buildType(
                                       instr.getDialectOpcode(), children))
                                 : type;
  };
  return copy(root);
}

void DSLTypeAnalysis::printType(DSLPrinter &printer, DSLTypeRef type) {
  type = resolve(type);
  if (auto scheme = type.getTypeI<DSLSchemeInstrRef>())
    return printType(printer, scheme.getBodyTy());
  if (auto function = type.getTypeI<DSLFuncInstrRef>()) {
    printer.str << "(";
    printType(printer, function.getParamTy());
    printer.str << " -> ";
    printType(printer, function.getRetTy());
    printer.str << ")";
    return;
  }
  if (auto tuple = type.getTypeI<DSLTupleInstrRef>()) {
    printer.str << "(";
    for (unsigned i = 0; i < tuple.getNumElements(); ++i) {
      if (i)
        printer.str << ", ";
      printType(printer, tuple.getElementTy(i));
    }
    printer.str << ")";
    return;
  }
  if (auto structure = type.getTypeI<DSLStructInstrRef>()) {
    printer.str << "struct {";
    for (auto instr : structure.getBody())
      if (auto binding = instr.dyn_as<DSLBindingInstrRef>())
        if (auto label = binding.getPattern().dyn_as<StringObjRef>())
          printer.str << " " << label->data << ";";
    printer.str << " }";
    return;
  }
  printer.printRefOrUse(type);
}

} // namespace dyno
