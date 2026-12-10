#include "dsl/passes/Elaborate.h"
#include "dsl/DSLPrinter.h"
#include "dsl/IRPatternAnalysis.h"
#include "dyno/HierBlockIterator.h"
#include "op/StructuredControlFlow.h"
#include "support/Debug.h"
#include "support/MacroUtil.h"
#include <utility>

namespace dyno {

ElabResult ElaboratePass::prepareTypeExpr(DSLValue value, unsigned level,
                                          bool typePosition) {
  InstrRef instr = nullref;
  if (auto ref = value.dyn_as<DSLValRef>()) {
    instr = ref.getDefI();
    if (instr.isOpc(DSL_AUTO)) {
      ref->ty = dsl_typename;
      auto insertion = build.changeInsertIt(instr);
      auto source = autoDebugInfo->addWithToken(instr);
      replaceName(instr, typeAnalysis.createTyVar(level));
      return {};
    }
    if (typePosition) {
      if (ref->ty)
        DYNO_EXPECT(unify(ref->ty, dsl_typename));
      else
        ref->ty = dsl_typename;
    }
    if (instr.isOpc(DSL_FUNC))
      return {};
  } else if (auto ref = value.dyn_as<DSLTyRef>())
    instr = ref.getDefI();
  else
    return {};
  if (instr.isOpc(DSL_STRUCT, DSL_REF))
    return {};
  bool typeComponents =
      value.is<DSLTyRef>() && instr.isOpc(DSL_FUNC, DSL_TUPLE);
  for (auto operand : instr.others())
    if (auto child = operand->dyn_as<DSLValue>())
      DYNO_EXPECT(prepareTypeExpr(child, level, typeComponents));
  return {};
}

static SmallVec<BlockRef, 2> getChildBodies(InstrRef instr) {
  SmallVec<BlockRef, 2> bodies;
  if (instr.isOpc(DSL_IR_PATTERN))
    return bodies;
  for (auto def : instr.defs())
    if (auto body = def->dyn_as<BlockRef>())
      bodies.push_back(body);
  return bodies;
}

static DSLTypeRef getYieldTy(BlockRef body) {
  InstrRef parent = body.defI();
  if (auto block = parent.dyn_as<DSLBlockInstrRef>())
    return block.getResult().as<DSLValRef>()->ty;
  if (auto branch = parent.dyn_as<DSLIfInstrRef>(); branch && branch.hasValue())
    return branch.getValue().as<DSLValRef>()->ty;
  return dsl_unit;
}

static ElabResult checkEmitDefs(DSLIRPatInstrInstrRef patInstr) {
  if (!patInstr.hasOps())
    return ElabError{ElabError::Kind::InvalidEmitDefs, patInstr};
  SmallVec<DSLValue, 8> ops{patInstr.getOps()};
  if (auto seq = patInstr.getOps().getDefI<DSLRegexInstrRef>();
      seq && seq.isOpc(DSL_REGEX_SEQ))
    ops = SmallVec<DSLValue, 8>(Range{seq.getElements()});
  for (auto [index, op] : Range{ops}.enumerate())
    if ((index == 0) != op.getDefI().isOpc(DSL_REGEX_DEF))
      return ElabError{ElabError::Kind::InvalidEmitDefs, op.getDefI()};
  return {};
}

static DSLAnnotateInstrRef findAnnotation(DSLValRef value) {
  for (auto use : value.uses())
    if (auto annotation = use.instr().dyn_as<DSLAnnotateInstrRef>();
        annotation && use == annotation.expr())
      return annotation;
  return nullref;
}

static BlockRef annotationBody(DSLAnnotateInstrRef annotation, CFG &cfg) {
  if (auto function = annotation.getExpr().getDefI<DSLFuncInstrRef>())
    return function.getBody();
  if (auto param = annotation.getExpr().getDefI<DSLParamInstrRef>())
    return cfg[param].blockRef();
  return nullref;
}

ElabResult ElaboratePass::unify(DSLTypeRef lhs, DSLTypeRef rhs) {
  auto result = typeAnalysis.unify(lhs, rhs);
  notify();
  return result;
}

void ElaboratePass::schedule(InstrRef instr, BlockRef block, unsigned frame) {
  if (BlockRef owner = blocks[block]->owner)
    ++blocks[owner]->outstanding;
  worklist.push_back({instr, block, false, frame});
}

DSLTypeRef ElaboratePass::applyFrame(const Work &work, DSLTypeRef type) {
  if (!work.frame)
    return typeAnalysis.resolve(type);
  return typeAnalysis.copyType(type, instances[work.frame].types);
}

ElabResult ElaboratePass::solveConversion(DSLTypeRef source, DSLTypeRef target,
                                          DSLValue input, const Work &work) {
  if (source == target || typeAnalysis.isLosslessConversion(source, target))
    return {};
  if (auto var = target.dyn_as<DSLTyVarRef>()) {
    if (typeAnalysis.state(var).typeParam)
      return waitOn(var, work);
    return unify(var, source);
  }
  if (auto var = source.dyn_as<DSLTyVarRef>())
    return waitOn(var, work);
  if ((source.is<DSLIntRef>() || source.is<DSLBoolRef>()) &&
      target.is<DSLIntRef>()) {
    auto evaluated = eval.evaluate(input);
    if (!evaluated && !work.frame &&
        (evaluated.error().kind == ElabError::Kind::UnresolvedType ||
         evaluated.error().kind == ElabError::Kind::UnresolvedFunction))
      return awaitEvaluation(std::move(evaluated), work).error();
    if (evaluated && typeAnalysis.isLosslessConversion(
                         source, target, evaluated->dyn_as<ConstantRef>()))
      return {};
  }
  auto from = source.getTypeI<DSLTupleInstrRef>();
  auto to = target.getTypeI<DSLTupleInstrRef>();
  if (from && to && from.getNumElements() == to.getNumElements()) {
    for (unsigned i = 0; i < from.getNumElements(); ++i)
      DYNO_EXPECT(solveConversion(typeAnalysis.resolve(from.getElementTy(i)),
                                  typeAnalysis.resolve(to.getElementTy(i)),
                                  dsl_unit, work));
    return {};
  }
  return unify(source, target);
}

ElabError ElaboratePass::waitOn(DSLTyVarRef ref, const Work &work) {
  if (typeAnalysis.state(ref).isGeneralized())
    return ElabError{ElabError::Kind::GeneralizedVariable, work.instr, ref};
  tyWaiting.get_ensure(ref).push_back(work);
  DYNO_DBG({
    dbgs() << "wait on ";
    dumpObj(ref, ctx);
    dbgs() << "\n  ";
    dumpInstr(DSLInstrRef(work.instr), ctx);
  });
  return ElabError{ElabError::Kind::Blocked};
}

void ElaboratePass::notify() {
  for (auto change : std::exchange(typeAnalysis.changes, {}))
    for (DSLTyVarRef var : {change.parent, change.child}) {
      auto entry = var ? tyWaiting.find(var) : nullptr;
      if (!entry)
        continue;
      for (auto work : std::exchange(*entry, {})) {
        DYNO_DBG({
          dbgs() << "retry after change to ";
          dumpObj(change.parent, ctx);
          dbgs() << "\n  ";
          dumpInstr(DSLInstrRef(work.instr), ctx);
        });
        worklist.push_back(work);
      }
    }
}

ElabResult ElaboratePass::elaborate(const Work &work) {
  InstrRef instr = work.instr;
  if (instr.is<DSLOperatorInstrRef>())
    return elaborateOperator(work);
  auto type =
      instr.getNumDefs() ? instr.def()->dyn_as<DSLTyRef>() : DSLTyRef(nullref);
  if (!type)
    return elaborateSource(work);
  if (instr.isOpc(DSL_STRUCT))
    return {};
  if (!instr.isOpc(DSL_FUNC, DSL_TUPLE))
    return ElabError{ElabError::Kind::UnsupportedInstruction, instr, type};
  for (auto operand : instr.others()) {
    DYNO_EXPECT(componentTy, typeAnalysis.typeOf(operand->as<DSLValue>()));
    DYNO_EXPECT(unify(componentTy, dsl_typename));
  }
  return {};
}

ElabResult ElaboratePass::runWorklist() {
  for (;;) {
    while (!worklist.empty()) {
      Work work = worklist.pop_front_val();
      InstrRef anchor = work.frame ? instances[work.frame].anchor : work.instr;
      auto insertion = build.changeInsertIt(anchor);
      auto source = autoDebugInfo->addWithToken(work.instr);
      auto result = elaborate(work);
      if (!result) {
        if (result.error().kind == ElabError::Kind::Blocked)
          continue;
        return withOrigin(std::move(result), work.instr);
      }
      if (BlockRef owner = blocks[work.block]->owner)
        --blocks[owner]->outstanding;
    }
    DYNO_EXPECT(progress, finalizeFunctionGroups());
    if (worklist.empty() && !progress)
      return {};
  }
}

ElabResult ElaboratePass::normalizeInstr(InstrRef instr) {
  for (auto operand : instr) {
    if (auto operandType = operand->dyn_as<DSLTypeRef>()) {
      DSLTypeRef type = typeAnalysis.resolve(operandType);
      if (!type.is<DSLTyRef>())
        DYNO_EXPECT(typeAnalysis.normalize(type));
      if (!operand.isDef())
        operand.replace(type);
    } else if (auto value = operand->dyn_as<DSLValRef>()) {
      DSLTypeRef type = typeAnalysis.resolve(value->ty);
      DYNO_EXPECT(typeAnalysis.normalize(type));
      value->ty = type;
    }
  }
  return {};
}

ElabResult ElaboratePass::orderTypes(BlockRef block) {
  SmallDenseMap<ObjRef<DSLTy>, uint8_t, 16> visited;
  SmallVec<InstrRef, 16> ordered;
  auto visit = [&](this auto &&self, DSLTyRef type) -> Result<bool, ElabError> {
    uint8_t status = visited[type];
    if (status == 1)
      return ElabError{ElabError::Kind::InfiniteType, type.getDefI(), type};
    if (status)
      return status == 2;
    visited[type] = 1;
    InstrRef instr = type.getDefI();
    bool nominal = instr.isOpc(DSL_STRUCT, DSL_ENUM);
    bool hoist = true;
    for (auto operand : instr.others()) {
      if (nominal || !hoist)
        break;
      hoist = !operand->is<DSLValRef>();
      if (auto child = operand->dyn_as<DSLTyRef>()) {
        DYNO_EXPECT(childHoist, self(child));
        hoist = childHoist;
      }
    }
    visited[type] = hoist ? 2 : 3;
    if (hoist && !nominal)
      ordered.push_back(instr);
    return hoist;
  };
  for (auto instr : HierBlockRange{block})
    if (instr.getNumDefs())
      if (auto type = instr.def()->dyn_as<DSLTyRef>())
        DYNO_EXPECT(visit(type));
  StableBlockIterator anchor{Range{block}.find_if([](InstrRef instr) {
    return !instr.getNumDefs() || !instr.def()->is<DSLTyRef>();
  })};
  for (auto instr : ordered) {
    ctx.getCFG()[instr].erase();
    (anchor.isEnd() ? block.end() : anchor.getBlockIter()).insertPrev(instr);
  }
  return {};
}

DSLValue ElaboratePass::findMember(DSLTypeRef type, StringObjRef name) {
  auto structure = type.getTypeI<DSLStructInstrRef>();
  if (!structure)
    return nullref;
  for (auto instr : structure.getBody())
    if (auto binding = instr.dyn_as<DSLBindingInstrRef>())
      if (auto label = binding.getPattern().dyn_as<StringObjRef>();
          label && label->data == name->data)
        return binding.getResult();
  return nullref;
}

template <typename T>
Result<T, ElabError> ElaboratePass::awaitEvaluation(Result<T, ElabError> result,
                                                    const Work &work) {
  if (result)
    return result;
  const ElabError &error = result.error();
  if (error.kind == ElabError::Kind::UnresolvedFunction) {
    DYNO_EXPECT(
        awaitFunction(error.origin.as<DSLFuncInstrRef>().getResult(), work));
    return ElabError{ElabError::Kind::UnresolvedWork, work.instr};
  }
  if (error.kind == ElabError::Kind::UnresolvedType)
    if (auto var = typeAnalysis.resolve(error.lhs).dyn_as<DSLTyVarRef>())
      return waitOn(var, work);
  return result;
}

ElabResult ElaboratePass::run(BlockRef block) {
  lastError.reset();
  worklist.clear();
  blocks.clear();
  typeAnalysis.reset();
  eval.clear();
  destroyMap.clear();
  destroyMap.resize(ctx.getStore<Instr>().numIDs());
  auto destroyHook = destroyMap.registerCreateHook(ctx.getStore<Instr>());
  tyWaiting.clear();
  instances.clear();
  instances.emplace_back();
  auto debug = autoDebugInfo.emplace(ctx);
  auto execute = [&]() -> ElabResult {
    blocks.get_ensure(block).emplace(BlockState{BlockState::Kind::Module});
    DYNO_EXPECT(prepareBlock(block));
    scheduleBlock(block);
    DYNO_EXPECT(runWorklist());
    for (auto [ref, entry] : blocks)
      if (entry && entry->owner == ref && !entry->published)
        return ElabError{ElabError::Kind::UnresolvedWork,
                         ctx.getStore<Block>().resolve(ref).defI()};
    for (auto [ref, pending] : tyWaiting)
      if (!pending.empty())
        return ElabError{ElabError::Kind::UnresolvedWork,
                         pending.front().instr};
    DYNO_EXPECT(eval.evaluateBindings(block));
    for (auto instr : HierBlockRange{block})
      DYNO_EXPECT(withOrigin(normalizeInstr(instr), instr));
    DYNO_EXPECT(orderTypes(block));
    worklist.clear();
    destroyMap.apply(ctx.getStore<Instr>(),
                     [&](InstrRef instr) { ctx.destroy(instr); });
    destroyMap.clear();
    return {};
  };
  auto result = execute();
  if (!result)
    lastError = result.error();
  return result;
}

ElabResult ElaboratePass::elaboratePattern(OperandRef pattern) {
  if (auto annotation =
          pattern->as<DSLValue>().getDefI<DSLAnnotateInstrRef>()) {
    DSLValue name = annotation.getExpr();
    if (auto binding = pattern.instr().dyn_as<DSLBindingInstrRef>();
        binding && binding.hasInitializer()) {
      annotation.expr().replace(binding.getInitializer());
      binding.initializer().replace(pattern->as<DSLValue>());
    } else
      annotation.expr().replace(pattern.instr().def()->as<DSLValue>());
    pattern.replace(name);
  }
  if (pattern->is<StringObjRef>() || pattern->is<DSLUnitRef>())
    return {};
  auto value = pattern->dyn_as<DSLValRef>();
  if (!value)
    return ElabError{ElabError::Kind::InvalidBinding, pattern.instr()};
  InstrRef instr = value.getDefI();
  if (instr.isOpc(DSL_TUPLE))
    return ElabError{ElabError::Kind::UnsupportedInstruction, pattern.instr()};
  auto variable = instr.dyn_as<DSLVarInstrRef>();
  if (!variable || value.getNumUses() != 1)
    return ElabError{ElabError::Kind::InvalidBinding, pattern.instr()};
  pattern.replace(variable.getName());
  ctx.destroyInstr(instr);
  return {};
}

DSLValue ElaboratePass::findDeclaration(DSLValue value) {
  for (InstrRef instr = value.getDefI(); instr; instr = value.getDefI()) {
    if (auto target = instr.dyn_as<DSLRefInstrRef>())
      value = target.getTarget();
    else if (auto annotation = instr.dyn_as<DSLAnnotateInstrRef>())
      value = annotation.getExpr();
    else if (auto conversion = instr.dyn_as<DSLConvertInstrRef>())
      value = conversion.getValue();
    else if (auto binding = instr.dyn_as<DSLBindingInstrRef>();
             binding && binding.hasInitializer())
      value = binding.getInitializer();
    else
      break;
  }
  return value;
}

void ElaboratePass::eraseInstr(InstrRef instr) {
  build.cfg[instr].erase();
  destroyMap.mark(instr);
}

void ElaboratePass::replaceName(InstrRef instr, DSLValue target) {
  auto value = instr.def()->as<DSLValRef>();
  instr.def().replace(FatDynObjRef<>(nullref));
  build.buildOp(DSL_REF, value, {target});
  eraseInstr(instr);
}

ElabResult ElaboratePass::elaborateSource(const Work &work) {
  InstrRef instr = work.instr;
  BlockState &scope = *blocks[work.block];
  if (auto yield = instr.dyn_as<DSLYieldInstrRef>();
      yield && (scope.kind == BlockState::Kind::Struct ||
                scope.kind == BlockState::Kind::Instance)) {
    DYNO_EXPECT(type, typeAnalysis.typeOf(yield.getValue()));
    return unify(type, dsl_unit);
  }
  if (auto yield = instr.dyn_as<DSLYieldInstrRef>();
      yield && scope.kind == BlockState::Kind::Block)
    return checkArg(yield.value(), getYieldTy(work.block), work);
  if (auto branch = instr.dyn_as<DSLIfInstrRef>())
    return elaborateIf(branch, work);
  BlockRef function = scope.function;
  if (auto ret = instr.dyn_as<DSLReturnInstrRef>()) {
    DSLTypeRef retTy = function ? blocks[function]->retTy : nullref;
    if (!retTy)
      return ElabError{ElabError::Kind::UnsupportedInstruction, instr};
    if (DSLTypeRef expected = blocks[function]->expectedRetTy)
      DYNO_EXPECT(checkArg(ret.value(), expected, work));
    else
      DYNO_EXPECT(instantiate(ret.value(), work));
    DYNO_EXPECT(type, typeAnalysis.typeOf(ret.getValue()));
    return unify(retTy, type);
  }
  auto value = instr.getNumDefs() ? instr.def()->dyn_as<DSLValRef>()
                                  : DSLValRef(nullref);
  if (!value)
    return ElabError{ElabError::Kind::UnsupportedInstruction, instr};
  auto finish = [&](DSLTypeRef type) {
    return unify(applyFrame(work, value->ty), type);
  };
  switch (*instr.getDialectOpcode()) {
  case *DSL_IR_PATTERN:
    return {};
  case *DSL_IR_EMIT:
    scheduleBlock(instr.as<DSLIREmitInstrRef>().getBody());
    [[fallthrough]];
  case *DSL_IR_REJECT:
    return finish(dsl_ir_update_ty);
  case *DSL_IR_PAT_OPC:
    return finish(dsl_ir_opcode_ty);
  case *DSL_IR_PAT_OBJ:
    return finish(dsl_ir_ref_ty);
  case *DSL_REGEX_SEQ:
  case *DSL_REGEX_DEF:
    for (auto element : instr.as<DSLRegexInstrRef>().elements())
      DYNO_EXPECT(checkArg(element, dsl_ir_ref_ty, work));
    return finish(dsl_ir_ref_ty);
  case *DSL_IR_PAT_INSTR: {
    auto patInstr = instr.as<DSLIRPatInstrInstrRef>();
    DYNO_EXPECT(checkEmitDefs(patInstr));
    DYNO_EXPECT(checkArg(patInstr.opc(), dsl_ir_opcode_ty, work));
    return finish(dsl_unit);
  }
  case *DSL_CPP_MACRO:
    for (auto arg : instr.as<DSLCppMacroInstrRef>().args())
      DYNO_EXPECT(instantiate(arg, work));
    return {};
  case *DSL_IR_PAT_TY:
  case *DSL_REGEX_ANY:
  case *DSL_REGEX_STAR:
  case *DSL_REGEX_PLUS:
  case *DSL_REGEX_OR:
  case *DSL_REGEX_UNORDERED:
  case *DSL_REGEX_USE:
  case *DSL_REGEX_NAME:
    return ElabError{ElabError::Kind::InvalidIRPattern, instr};
  default:
    break;
  }
  if (auto annotation = instr.dyn_as<DSLAnnotateInstrRef>()) {
    DYNO_EXPECT(target, awaitEvaluation(
                            eval.evaluateType(annotation.getTyExpr()), work));
    if (auto binding = annotation.getExpr().getDefI<DSLBindingInstrRef>();
        binding && !binding.hasInitializer()) {
      DYNO_EXPECT(type, typeAnalysis.typeOf(binding.getResult()));
      DYNO_EXPECT(unify(type, target));
    } else
      DYNO_EXPECT(checkArg(annotation.expr(), target, work));
    DYNO_EXPECT(finish(target));
    replaceName(instr, annotation.getExpr());
    return {};
  }
  if (auto conversion = instr.dyn_as<DSLConvertInstrRef>())
    return solveConversion(applyFrame(work, conversion.getSourceTy()),
                           applyFrame(work, conversion.getTargetTy()),
                           conversion.getValue(), work);
  if (auto function = instr.dyn_as<DSLFuncInstrRef>()) {
    BlockRef body = function.getBody();
    auto param = (*body.begin()).def()->as<DSLValRef>();
    DSLAnnotateInstrRef annotations[] = {findAnnotation(param),
                                         findAnnotation(value)};
    DSLTypeRef annotated = nullref;
    for (auto annotation : annotations) {
      if (!annotation)
        continue;
      DYNO_EXPECT(type, awaitEvaluation(
                            eval.evaluateType(annotation.getTyExpr()), work));
      DYNO_EXPECT(unify(annotation.getExpr().as<DSLValRef>()->ty, type));
      annotated = type;
    }
    unsigned level = blocks[body]->level;
    DSLTypeRef retTy = typeAnalysis.createTyVar(level);
    if (auto signature = annotations[1] ? getFuncShape(annotated) : nullref) {
      retTy = signature.getRetTy();
      blocks[body]->expectedRetTy = retTy;
    }
    blocks[body]->retTy = retTy;
    DYNO_EXPECT(finish(
        build.buildType(DSL_FUNC, ArrayRef<DSLTypeRef>{retTy, param->ty})));
    if (typeAnalysis.resolve(param->ty).is<DSLTypenameRef>() &&
        !blocks[body]->typeParam)
      blocks[body]->typeParam = typeAnalysis.createTyVar(level, true);
    for (auto annotation : annotations) {
      if (!annotation)
        continue;
      DYNO_EXPECT(type, typeAnalysis.typeOf(annotation.getExpr()));
      DYNO_EXPECT(unify(annotation.getResult().as<DSLValRef>()->ty, type));
      auto insertion = build.changeInsertIt(annotation);
      auto source = autoDebugInfo->addWithToken(annotation);
      replaceName(annotation, annotation.getExpr());
    }
    if (InstrRef yield = getBlockYield(body)) {
      auto insertion = build.changeInsertIt(yield);
      auto source = autoDebugInfo->addWithToken(yield);
      build.buildReturn(yield.as<DSLYieldInstrRef>().getValue());
      eraseInstr(yield);
    }
    scheduleBlock(body);
    return {};
  }
  if (auto structure = instr.dyn_as<DSLStructInstrRef>()) {
    if (function)
      return ElabError{ElabError::Kind::UnsupportedInstruction, instr};
    BlockRef body = structure.getBody();
    structure.body().replace(FatDynObjRef<>(nullref));
    DSLTyRef type = build.buildStructType(body);
    DYNO_EXPECT(finish(dsl_typename));
    scheduleBlock(body);
    replaceName(instr, type);
    return {};
  }
  if (auto block = instr.dyn_as<DSLBlockInstrRef>()) {
    if (!getBlockYield(block.getBody()))
      DYNO_EXPECT(finish(dsl_unit));
    scheduleBlock(block.getBody());
    return {};
  }
  if (auto instance = instr.dyn_as<DSLInstanceInstrRef>()) {
    DYNO_EXPECT(evaluated,
                awaitEvaluation(eval.evaluate(instance.getTy()), work));
    auto type = evaluated.dyn_as<DSLTyRef>();
    if (!type || !type.getDefI().isOpc(DSL_STRUCT))
      return ElabError{ElabError::Kind::InvalidType, instr};
    DYNO_EXPECT(finish(type));
    blocks[instance.getBody()]->instanceTy = type;
    scheduleBlock(instance.getBody());
    return {};
  }
  if (auto access = instr.dyn_as<DSLAccessInstrRef>()) {
    DYNO_EXPECT(baseTy, typeAnalysis.typeOf(access.getBase()));
    DSLTypeRef type = applyFrame(work, baseTy);
    bool namespaceAccess = type.is<DSLTypenameRef>();
    if (namespaceAccess) {
      DYNO_EXPECT(evaluated,
                  awaitEvaluation(eval.evaluate(access.getBase()), work));
      auto nominal = evaluated.dyn_as<DSLTypeRef>();
      if (!nominal)
        return ElabError{ElabError::Kind::InvalidType, instr};
      type = applyFrame(work, nominal);
    }
    if (auto var = type.dyn_as<DSLTyVarRef>())
      return waitOn(var, work);
    if (auto builtin = type.dyn_as<DSLBuiltinTyRef>();
        builtin && builtin.getKind() == DSLBuiltinTyKind::IRRef &&
        access.getMember()->data == "replace")
      return finish(build.buildType(
          DSL_FUNC, ArrayRef<DSLTypeRef>{dsl_ir_update_ty, dsl_ir_ref_ty}));
    DSLValue found = findMember(type, access.getMember());
    if (!found)
      return ElabError{ElabError::Kind::UnknownMember, instr, type, nullref,
                       access.getMember()};
    DYNO_EXPECT(member, awaitFunction(found, work));
    DYNO_EXPECT(memberTy, typeAnalysis.typeOf(member));
    if (auto var = memberTy.dyn_as<DSLTyVarRef>())
      return waitOn(var, work);
    if (getFuncShape(memberTy))
      return finishReference(work, member);
    if (namespaceAccess)
      return ElabError{ElabError::Kind::InvalidInitializer, instr, type,
                       nullref, access.getMember()};
    return finish(memberTy);
  }
  if (auto param = instr.dyn_as<DSLParamInstrRef>())
    return param.getPattern().is<DSLUnitRef>() ? finish(dsl_unit)
                                               : ElabResult{};
  if (auto binding = instr.dyn_as<DSLBindingInstrRef>()) {
    if (scope.kind == BlockState::Kind::Struct) {
      if (!binding.hasInitializer())
        return {};
      DYNO_EXPECT(target, awaitFunction(binding.getInitializer(), work));
      DYNO_EXPECT(type, typeAnalysis.typeOf(target));
      return finish(type);
    }
    if (scope.kind == BlockState::Kind::Instance) {
      StringObjRef name = binding.getPattern().as<StringObjRef>();
      DSLValue member = findMember(scope.instanceTy, name);
      if (!member)
        return ElabError{ElabError::Kind::UnknownMember, instr,
                         scope.instanceTy, nullref, name};
      DYNO_EXPECT(type, typeAnalysis.typeOf(member));
      if (auto var = type.dyn_as<DSLTyVarRef>())
        return waitOn(var, work);
      if (getFuncShape(type))
        return ElabError{ElabError::Kind::InvalidInitializer, instr, type,
                         nullref, name};
      DYNO_EXPECT(checkArg(binding.initializer(), type, work));
    }
    return finish(dsl_unit);
  }
  if (auto ref = instr.dyn_as<DSLRefInstrRef>()) {
    DYNO_EXPECT(target, awaitFunction(ref.getTarget(), work));
    if (function)
      if (InstrRef field = target.getDefI(); field && field.isOpc(DSL_DEF)) {
        DYNO_EXPECT(type, typeAnalysis.typeOf(target));
        if (auto var = type.dyn_as<DSLTyVarRef>())
          return waitOn(var, work);
        if (!getFuncShape(type))
          return ElabError{ElabError::Kind::UnsupportedInstruction, instr};
      }
    return finishReference(work, target);
  }
  if (auto literal = instr.dyn_as<DSLIntLitInstrRef>()) {
    uint32_t width = literal.getLiteral().getNumBits();
    auto integer = DSLIntRef(width, literal.isSigned());
    if (!width)
      return ElabError{ElabError::Kind::InvalidType, instr, integer};
    return finish(integer);
  }
  if (instr.is<DSLBoolLitInstrRef>())
    return finish(dsl_bool);
  if (instr.is<DSLStringLitInstrRef>())
    return finish(dsl_string);
  if (auto tuple = instr.dyn_as<DSLTupleInstrRef>()) {
    SmallVec<DSLTypeRef, 4> elements;
    for (auto element : tuple.elements()) {
      DYNO_EXPECT(instantiate(element, work));
      DYNO_EXPECT(type, typeAnalysis.typeOf(element->as<DSLValue>()));
      elements.push_back(type);
    }
    return finish(build.buildType(DSL_TUPLE, elements));
  }
  if (auto apply = instr.dyn_as<DSLApplyInstrRef>()) {
    DYNO_EXPECT(instantiate(apply.callee(), work));
    DYNO_EXPECT(instantiate(apply.arg(), work));
    DYNO_EXPECT(signature, typeAnalysis.typeOf(apply.getCallee()));
    if (auto var = signature.dyn_as<DSLTyVarRef>()) {
      if (BlockRef function = findFunction(apply.getCallee())) {
        if (!blocks[function]->published && !work.recursive)
          DYNO_EXPECT(awaitFunction(apply.getCallee(), work));
        return waitOn(var, work);
      }
      bool member = bool(apply.getCallee().getDefI<DSLAccessInstrRef>());
      bool param =
          bool(findDeclaration(apply.getCallee()).getDefI<DSLParamInstrRef>());
      if (!member && !param)
        return waitOn(var, work);
      DYNO_EXPECT(arg, typeAnalysis.typeOf(apply.getArg()));
      DSLTyRef expected =
          build.buildType(DSL_FUNC, ArrayRef<DSLTypeRef>{value->ty, arg});
      return unify(signature, expected);
    }
    auto shape = getFuncShape(signature);
    if (!shape)
      return ElabError{ElabError::Kind::NotCallable, instr, signature};
    auto instance =
        findDeclaration(apply.getCallee()).getDefI<DSLSchemeApplyInstrRef>();
    if (BlockRef body =
            findFunction(instance ? instance.getGeneric() : apply.getCallee());
        body && blocks[body]->typeParam) {
      DSLTypeRef witness = typeAnalysis.resolve(blocks[body]->typeParam);
      if (instance) {
        DYNO_EXPECT(generic, typeAnalysis.typeOf(instance.getGeneric()));
        auto scheme = generic.getTypeI<DSLSchemeInstrRef>();
        for (auto [param, arg] : scheme.getParams().zip(instance.getArgs()))
          if (param == witness)
            witness = arg;
      }
      DYNO_EXPECT(actual,
                  awaitEvaluation(eval.evaluateType(apply.getArg()), work));
      DYNO_EXPECT(unify(witness, actual));
    }
    DYNO_EXPECT(checkArg(apply.arg(), shape.getParamTy(), work));
    return finish(shape.getRetTy());
  }
  return ElabError{ElabError::Kind::UnsupportedInstruction, instr};
}

ElabResult ElaboratePass::checkArg(OperandRef arg, DSLTypeRef paramTy,
                                   const Work &work) {
  paramTy = typeAnalysis.resolve(paramTy);
  if (paramTy.is<DSLTypenameRef>() && arg->is<DSLTypeRef>())
    return {};
  auto hole = paramTy.dyn_as<DSLTyVarRef>();
  if (!work.instr.isOpc(DSL_ANNOTATE) || !hole ||
      typeAnalysis.state(hole).typeParam)
    DYNO_EXPECT(instantiate(arg, work));
  auto input = arg->as<DSLValue>();
  DYNO_EXPECT(source, typeAnalysis.typeOf(input));
  if (source == paramTy)
    return {};
  if (hole && !typeAnalysis.state(hole).typeParam)
    return unify(paramTy, source);
  // FIXME: Is this true for all implicit conversions?
  if (paramTy.is<DSLBuiltinTyRef>() || paramTy.is<DSLBoolRef>() ||
      source.is<DSLBuiltinTyRef>())
    return unify(paramTy, source);
  auto tuple = input.getDefI<DSLTupleInstrRef>();
  if (auto target = paramTy.getTypeI<DSLTupleInstrRef>(); tuple && target) {
    if (tuple.getNumElements() != target.getNumElements())
      return ElabError{ElabError::Kind::TypeMismatch, arg.instr(), source,
                       paramTy};
    SmallVec<DSLValue, 4> elements;
    elements.push_back_range(tuple.getElements());
    auto copy = build.buildOp(DSL_TUPLE, elements).as<DSLTupleInstrRef>();
    copy.getResult().as<DSLValRef>()->ty = paramTy;
    auto insertion = build.changeInsertIt(copy);
    for (unsigned i = 0; i < copy.getNumElements(); ++i)
      DYNO_EXPECT(checkArg(copy.element(i), target.getElementTy(i), work));
    arg.replace(copy.getResult());
    return {};
  }
  auto converted = ctx.getStore<DSLVal>().create();
  converted->ty = paramTy;
  InstrRef conversion = build.buildConvert(converted, input, source, paramTy);
  arg.replace(converted);
  schedule(conversion, work.block);
  return {};
}

ElabResult ElaboratePass::declare(StringObjRef name, DSLValue value) {
  if (name->data == "_")
    return {};
  BlockState::Binding &binding = blocks[scopes.back()]->bindings[name->data];
  if (binding.declared)
    return ElabError{ElabError::Kind::DuplicateName, nullref, nullref, nullref,
                     name};
  binding.declared = true;
  binding.visible = value;
  return {};
}

DSLValue ElaboratePass::lookup(StringRef name) {
  auto find = [&](DSLValue BlockState::Binding::*field) -> DSLValue {
    for (auto block : Range{scopes}.reverse()) {
      auto &bindings = blocks[block]->bindings;
      auto found = bindings.find(name);
      if (found != bindings.end() && found.val().*field)
        return found.val().*field;
    }
    return nullref;
  };
  if (DSLValue visible = find(&BlockState::Binding::visible))
    return visible;
  if (!blocks[scopes.back()]->function)
    return nullref;
  // A permitted forward reference does not hide an already visible capture.
  return find(&BlockState::Binding::forward);
}

void ElaboratePass::createChildStates(BlockRef block) {
  unsigned level = blocks[block]->level;
  BlockRef owner = blocks[block]->owner;
  BlockRef function = blocks[block]->function;
  for (auto instr : block) {
    auto bodies = getChildBodies(instr);
    if (bodies.empty())
      continue;
    auto kind = instr.isOpc(DSL_FUNC)       ? BlockState::Kind::Function
                : instr.isOpc(DSL_STRUCT)   ? BlockState::Kind::Struct
                : instr.isOpc(DSL_INSTANCE) ? BlockState::Kind::Instance
                                            : BlockState::Kind::Block;
    auto binding = instr.isOpc(DSL_FUNC)
                       ? instr.as<DSLFuncInstrRef>().findBinding()
                       : DSLBindingInstrRef(nullref);
    for (auto body : bodies)
      blocks.get_ensure(body) =
          BlockState{kind, binding ? body : owner, level + 1,
                     kind == BlockState::Kind::Function ? body
                     : kind == BlockState::Kind::Block  ? function
                                                        : nullref};
    if (!binding)
      continue;
    BlockRef body = bodies.front();
    if (owner)
      blocks[owner]->dependencies.push_back(body);
    StringRef name = binding.getPattern().as<StringObjRef>()->data;
    blocks[body]->bindings[name].visible = instr.def()->as<DSLValue>();
  }
}

ElabResult ElaboratePass::checkBinding(DSLBindingInstrRef binding,
                                       BlockRef block) {
  BlockState::Kind kind = blocks[block]->kind;
  bool members =
      kind == BlockState::Kind::Struct || kind == BlockState::Kind::Instance;
  bool local =
      kind == BlockState::Kind::Function || kind == BlockState::Kind::Block;
  if (members && binding.isOpc(DSL_LET))
    return ElabError{ElabError::Kind::InvalidInitializer, binding};
  if (local && binding.isOpc(DSL_DEF))
    return ElabError{ElabError::Kind::UnsupportedInstruction, binding};
  if (!binding.hasInitializer() && kind != BlockState::Kind::Struct)
    return ElabError{ElabError::Kind::InvalidInitializer, binding};
  auto name = binding.getPattern().dyn_as<StringObjRef>();
  if (!name || (members && name->data == "_"))
    return ElabError{ElabError::Kind::InvalidBinding, binding};
  if (!local && name->data != "_")
    blocks[block]->bindings[name->data].forward =
        kind == BlockState::Kind::Struct ? binding.getResult()
                                         : binding.getInitializer();
  return {};
}

ElabResult ElaboratePass::prepareBlock(BlockRef block) {
  for (StableBlockIterator it{block.begin()}; !it.isEnd();) {
    InstrRef instr = *it++;
    if (auto match = instr.dyn_as<DSLIRMatchInstrRef>())
      DYNO_EXPECT(prepareIRMatch(match));
    else if (auto emit = instr.dyn_as<DSLIREmitInstrRef>())
      DYNO_EXPECT(prepareIREmit(emit));
    else if (auto binding = instr.dyn_as<DSLBindingInstrRef>())
      DYNO_EXPECT(elaboratePattern(binding.pattern()));
    else if (auto function = instr.dyn_as<DSLFuncInstrRef>();
             function && !function.isTy())
      DYNO_EXPECT(elaboratePattern(
          (*function.getBody().begin()).as<DSLParamInstrRef>().pattern()));
  }
  createChildStates(block);

  unsigned level = blocks[block]->level;
  for (StableBlockIterator it{block.begin()}; !it.isEnd();) {
    auto annotation = (*it++).dyn_as<DSLAnnotateInstrRef>();
    if (!annotation)
      continue;
    BlockRef body = annotationBody(annotation, build.cfg);
    unsigned annotationLevel = body ? blocks[body]->level : level;
    auto result = annotation.getResult().as<DSLValRef>();
    if (!result->ty)
      result->ty = typeAnalysis.createTyVar(annotationLevel);
    DYNO_EXPECT(prepareTypeExpr(annotation.getTyExpr(), annotationLevel));
  }

  scopes.push_back(block);
  auto frame = RAIIToken{*this};
  for (StableBlockIterator it{block.begin()}; !it.isEnd();) {
    InstrRef instr = *it++;
    if (instr.isOpc(DSL_AUTO)) {
      DYNO_EXPECT(prepareTypeExpr(instr.def()->as<DSLValue>(), level));
      continue;
    }
    for (auto def : instr.defs())
      if (auto value = def->dyn_as<DSLValRef>(); value && !value->ty)
        value->ty = typeAnalysis.createTyVar(
            level + unsigned(bool(findFunction(value))));
    if (auto binding = instr.dyn_as<DSLBindingInstrRef>())
      DYNO_EXPECT(checkBinding(binding, block));
  }
  for (StableBlockIterator it{block.begin()}; !it.isEnd();) {
    InstrRef instr = *it++;
    auto insertion = build.changeInsertIt(instr);
    auto source = autoDebugInfo->addWithToken(instr);
    DYNO_EXPECT(withOrigin(prepareNames(instr, block), instr));
  }
  return {};
}

ElabResult ElaboratePass::prepareNames(InstrRef instr, BlockRef block) {
  if (auto variable = instr.dyn_as<DSLVarInstrRef>()) {
    StringObjRef name = variable.getName();
    DSLValue target = lookup(name->data);
    if (!target)
      return ElabError{ElabError::Kind::UnknownName, instr, nullref, nullref,
                       name};
    replaceName(instr, target);
    return {};
  }
  if (auto param = instr.dyn_as<DSLParamInstrRef>())
    if (auto name = param.getPattern().dyn_as<StringObjRef>())
      return declare(name, param.getResult());
  if (auto binding = instr.dyn_as<DSLBindingInstrRef>())
    return declare(binding.getPattern().as<StringObjRef>(),
                   blocks[block]->kind == BlockState::Kind::Struct
                       ? binding.getResult()
                       : binding.getInitializer());
  for (auto body : getChildBodies(instr))
    DYNO_EXPECT(prepareBlock(body));
  return {};
}

void ElaboratePass::scheduleBlock(BlockRef block) {
  for (auto instr : block)
    if (auto annotation = instr.dyn_as<DSLAnnotateInstrRef>();
        !annotation || !annotationBody(annotation, build.cfg))
      schedule(instr, block);
}

ElabResult ElaboratePass::elaborateIf(DSLIfInstrRef branch, const Work &work) {
  DYNO_EXPECT(instantiate(branch.cond(), work));
  DYNO_EXPECT(condTy, typeAnalysis.typeOf(branch.getCond()));
  DYNO_EXPECT(unify(condTy, dsl_bool));
  auto bodies = getChildBodies(branch);
  if (branch.hasValue() &&
      Range{bodies}.all([](BlockRef body) { return !getBlockYield(body); }))
    DYNO_EXPECT(unify(branch.getValue().as<DSLValRef>()->ty, dsl_unit));
  for (auto body : bodies)
    scheduleBlock(body);
  return {};
}

BlockRef ElaboratePass::findFunction(DSLValue value) {
  auto function = findDeclaration(value).getDefI<DSLFuncInstrRef>();
  if (!function)
    return nullref;
  BlockRef body = function.getBody();
  return blocks[body]->owner == body ? body : BlockRef(nullref);
}

bool ElaboratePass::preservesScheme(InstrRef instr) {
  auto value = instr.def()->as<DSLValRef>();
  for (auto use : value.uses()) {
    // Retired instructions keep their operand uses until deferred destruction.
    if (!build.cfg.contains(use.instr()))
      continue;
    auto binding = use.instr().dyn_as<DSLBindingInstrRef>();
    auto annotation = use.instr().dyn_as<DSLAnnotateInstrRef>();
    if ((binding && use == binding.initializer()) ||
        (annotation && use == annotation.expr()))
      return true;
  }
  return false;
}

Result<DSLValue, ElabError> ElaboratePass::awaitFunction(DSLValue value,
                                                         const Work &work) {
  BlockRef target = findFunction(value);
  if (!target)
    return value;
  if (blocks[target]->published)
    return target.defI().as<DSLFuncInstrRef>().getResult();
  if (BlockRef caller = blocks[work.block]->owner) {
    blocks[caller]->dependencies.push_back(target);
    if (work.recursive)
      return target.defI().as<DSLFuncInstrRef>().getResult();
  }
  blocks[target]->waiting.push_back(work);
  return ElabError{ElabError::Kind::Blocked};
}

ElabResult ElaboratePass::finishReference(const Work &work, DSLValue target) {
  auto value = work.instr.def()->as<DSLValRef>();
  DYNO_EXPECT(type, typeAnalysis.typeOf(target));
  bool scheme = bool(type.getTypeI<DSLSchemeInstrRef>());
  if (work.frame)
    return scheme ? instantiate(target, applyFrame(work, value->ty), work)
                  : unify(applyFrame(work, value->ty), type);
  if (scheme && !preservesScheme(work.instr)) {
    work.instr.def().replace(FatDynObjRef<>(nullref));
    auto result = instantiate(target, value->ty, work, value);
    eraseInstr(work.instr);
    return result;
  }
  DYNO_EXPECT(unify(value->ty, type));
  if (auto ref = work.instr.dyn_as<DSLRefInstrRef>()) {
    if (ref.getTarget() != target)
      ref.target().replace(target);
  } else
    replaceName(work.instr, target);
  return {};
}

ElabResult ElaboratePass::instantiate(OperandRef operand, const Work &work) {
  auto generic = operand->as<DSLValue>();
  DYNO_EXPECT(type, typeAnalysis.typeOf(generic));
  if (!type.getTypeI<DSLSchemeInstrRef>())
    return {};
  auto result = ctx.getStore<DSLVal>().create();
  result->ty = typeAnalysis.createTyVar(blocks[work.block]->level);
  DYNO_EXPECT(instantiate(generic, result->ty, work, result));
  operand.replace(result);
  return {};
}

ElabResult ElaboratePass::instantiate(DSLValue generic, DSLTypeRef resultTy,
                                      const Work &work, DSLValRef result) {
  DYNO_EXPECT(type, typeAnalysis.typeOf(generic));
  auto scheme = type.getTypeI<DSLSchemeInstrRef>();
  Instance instance;
  SmallVec<DSLTypeRef, 4> args;
  for (auto param : scheme.getParams()) {
    DSLTyVarRef arg = typeAnalysis.createTyVar(
        blocks[work.block]->level, typeAnalysis.state(param).typeParam);
    args.push_back(arg);
    instance.types[param] = arg;
  }
  DYNO_EXPECT(unify(resultTy,
                    typeAnalysis.copyType(scheme.getBodyTy(), instance.types)));
  instance.anchor = result ? build.buildSchemeApply(result, generic, args)
                           : instances[work.frame].anchor;
  BlockRef function = findFunction(generic);
  if (!function)
    return {};
  for (auto requirement : blocks[function]->requirements) {
    Instance copy = instance;
    for (auto [var, arg] : instances[requirement.frame].types)
      copy.types[var] = typeAnalysis.copyType(arg, instance.types);
    instances.push_back(std::move(copy));
    schedule(requirement.instr, work.block, instances.size() - 1);
  }
  return {};
}

bool ElaboratePass::belongsTo(ArrayRef<BlockRef> group, const Work &work) {
  return Range{group}.find(blocks[work.block]->owner) != group.end();
}

Result<SmallVec<DSLTypeRef, 8>, ElabError>
ElaboratePass::retainRequirements(ArrayRef<BlockRef> group) {
  auto requirementTys = [&](const Work &work) {
    SmallVec<DSLTypeRef, 4> types;
    InstrRef instr = work.instr;
    for (auto operand : instr)
      if (auto value = operand->dyn_as<DSLValRef>())
        types.push_back(applyFrame(work, value->ty));
      else if (auto type = operand->dyn_as<DSLTypeRef>())
        types.push_back(applyFrame(work, type));
    BlockRef home = blocks[build.cfg[instr].blockRef()]->owner;
    if (DSLTyVarRef witness = blocks[home]->typeParam)
      types.push_back(applyFrame(work, witness));
    return types;
  };
  auto retainable = [](const Work &work) {
    return work.instr.is<DSLOperatorInstrRef>() ||
           work.instr.isOpc(DSL_ACCESS, DSL_CONVERT);
  };
  for (auto [var, works] : tyWaiting)
    for (auto work : works)
      if (belongsTo(group, work) && !retainable(work))
        for (auto local :
             typeAnalysis.collectGeneralizableVars(requirementTys(work), 0))
          typeAnalysis.state(local).level = 0;
  SmallVec<std::pair<Work, SmallVec<DSLTypeRef, 4>>, 4> candidates;
  for (auto [var, works] : tyWaiting) {
    SmallVec<Work, 2> keep;
    for (auto work : works) {
      SmallVec<DSLTypeRef, 4> types;
      if (belongsTo(group, work) && retainable(work))
        types = requirementTys(work);
      BlockRef owner = blocks[work.block]->owner;
      if (types.empty() ||
          typeAnalysis.collectGeneralizableVars(types, blocks[owner]->level)
              .empty()) {
        keep.push_back(work);
        continue;
      }
      --blocks[owner]->outstanding;
      candidates.push_back({work, std::move(types)});
    }
    works = std::move(keep);
  }
  SmallVec<Work, 4> retained;
  SmallVec<DSLTypeRef, 8> pendingTys;
  for (auto it = candidates.begin(); it != candidates.end(); ++it) {
    auto &[work, types] = *it;
    auto sameInputs = [&](const auto &other) {
      return other.first.instr == work.instr &&
             Range{other.second}.drop_front().equals(
                 Range{types}.drop_front(), [&](auto lhs, auto rhs) {
                   return typeAnalysis.resolve(lhs) ==
                          typeAnalysis.resolve(rhs);
                 });
    };
    if (auto prior = Range{candidates.begin(), it}.find_if(sameInputs);
        prior != it) {
      DYNO_EXPECT(unify(prior->second.front(), types.front()));
      continue;
    }
    retained.push_back(work);
    pendingTys.push_back_range(Range{types});
  }
  for (auto member : group)
    blocks[member]->requirements = retained;
  return pendingTys;
}

void ElaboratePass::publishGroup(ArrayRef<BlockRef> group,
                                 ArrayRef<DSLTypeRef> pendingTys) {
  SmallVec<std::pair<BlockRef, DSLTyRef>, 4> publications;
  for (auto member : group) {
    auto function = member.defI().as<DSLFuncInstrRef>();
    SmallVec<DSLTypeRef, 8> roots{Range{pendingTys}};
    DSLTypeRef body =
        typeAnalysis.resolve(function.getResult().as<DSLValRef>()->ty);
    roots.push_back(body);
    if (DSLTyVarRef witness = blocks[member]->typeParam)
      roots.push_back(witness);
    auto params =
        typeAnalysis.collectGeneralizableVars(roots, blocks[member]->level);
    auto insertion = build.changeInsertIt(function);
    auto source = autoDebugInfo->addWithToken(function);
    publications.push_back({member, params.empty()
                                        ? DSLTyRef(nullref)
                                        : build.buildScheme(body, params)});
  }
  // Freeze and publish only after every scheme in the recursive group exists.
  for (auto [member, scheme] : publications)
    if (scheme)
      for (auto param : scheme.getDefI().as<DSLSchemeInstrRef>().getParams())
        typeAnalysis.state(param).generalize(param);
  for (auto [member, scheme] : publications) {
    blocks[member]->published = true;
    for (auto work : std::exchange(blocks[member]->waiting, {}))
      worklist.push_back(work);
    if (scheme)
      member.defI().as<DSLFuncInstrRef>().getResult().as<DSLValRef>()->ty =
          scheme;
  }
}

Result<bool, ElabError> ElaboratePass::finalizeFunctionGroups() {
  auto reachable = [&](BlockRef from) {
    SmallVec<BlockRef, 8> found{from};
    for (size_t i = 0; i < found.size(); ++i)
      for (auto dependency : blocks[found[i]]->dependencies)
        if (!blocks[dependency]->published &&
            Range{found}.find(dependency) == found.end())
          found.push_back(dependency);
    return found;
  };
  bool progress = false;
  for (auto [ref, entry] : blocks) {
    if (!entry || entry->owner != ref || entry->published || !entry->retTy)
      continue;
    BlockRef root = ctx.getStore<Block>().resolve(ref);
    auto group = reachable(root);
    auto cyclic = [&](BlockRef member) {
      auto back = reachable(member);
      return blocks[member]->retTy && Range{back}.find(root) != back.end();
    };
    if (!Range{group}.all(cyclic))
      continue;
    for (auto member : group)
      for (auto work : std::exchange(blocks[member]->waiting, {})) {
        if (!belongsTo(group, work)) {
          blocks[member]->waiting.push_back(work);
          continue;
        }
        work.recursive = true;
        worklist.push_back(work);
        progress = true;
      }
    if (!worklist.empty())
      continue;
    unsigned outstanding = 0;
    for (auto member : group)
      outstanding += blocks[member]->outstanding;
    for (auto [var, works] : tyWaiting)
      for (auto work : works)
        outstanding -= belongsTo(group, work);
    if (outstanding)
      continue;
    DYNO_EXPECT(pendingTys, retainRequirements(group));
    publishGroup(group, pendingTys);
    progress = true;
  }
  return progress;
}

ElabResult ElaboratePass::elaborateOperator(const Work &work) {
  auto instr = work.instr.as<DSLOperatorInstrRef>();
  DSLTypeRef resultTy = applyFrame(work, instr.getResult().as<DSLValRef>()->ty);
  auto convert = [&](OperandRef operand, DSLTypeRef expected) -> ElabResult {
    if (!work.frame)
      return checkArg(operand, expected, work);
    auto input = operand->as<DSLValue>();
    DYNO_EXPECT(type, typeAnalysis.typeOf(input));
    return solveConversion(applyFrame(work, type), expected, input, work);
  };
  if (instr.isShift())
    DYNO_EXPECT(convert(instr.rhs(), DSLIntRef(32, false)));
  if (instr.returnsBool())
    DYNO_EXPECT(unify(resultTy, dsl_bool));
  SmallVec<DSLTypeRef, 4> types;
  for (auto operand : instr.others()) {
    DYNO_EXPECT(operandTy, typeAnalysis.typeOf(operand->as<DSLValue>()));
    DSLTypeRef type = applyFrame(work, operandTy);
    if (auto var = type.dyn_as<DSLTyVarRef>())
      return waitOn(var, work);
    types.push_back(type);
  }
  DSLTypeRef first = types.front();
  if (!instr.isShift() && types.size() == 2 && first != types[1]) {
    first = typeAnalysis.commonIntTy(first, types[1]);
    if (!first)
      return ElabError{ElabError::Kind::TypeMismatch, instr, types[0],
                       types[1]};
  }
  bool supported = (first.is<DSLIntRef>() && !instr.isOpc(DSL_NOT)) ||
                   (first.is<DSLBoolRef>() &&
                    (instr.isEquality() || instr.isOpc(DSL_NOT))) ||
                   (first.is<DSLStringRef>() &&
                    (instr.isEquality() || instr.isOpc(DSL_ADD)));
  if (!supported)
    return ElabError{ElabError::Kind::UnsupportedOperator, instr, first};
  if (!instr.isShift())
    for (auto operand : instr.others())
      DYNO_EXPECT(convert(operand, first));
  if (!instr.returnsBool())
    DYNO_EXPECT(unify(resultTy, first));
  return {};
}

ElabResult ElaboratePass::prepareIRMatch(DSLIRMatchInstrRef match) {
  BlockRef patternBody = match.getBody();
  if (patternBody.empty())
    return ElabError{ElabError::Kind::EmptyPattern, match};
  IRPatternAnalysis analysis;
  DYNO_EXPECT(analysis.run(patternBody));
  auto insertion = build.changeInsertIt(match);
  auto source = autoDebugInfo->addWithToken(match);
  auto value = match.getResult().as<DSLValRef>();
  match.body().replace(FatDynObjRef<>(nullref));
  match.result().replace(FatDynObjRef<>(nullref));
  BlockRef body = build.cfg.createBlock();
  build.buildInstrRaw(DSL_STRUCT, ArrayRef<DSLValue>{value, body},
                      ArrayRef<DSLValue>{});
  auto inner = build.changeInsertIt(body);
  auto &strings = ctx.getStore<StringObj>();
  SmallVec<DSLValRef, 8> fields;
  for (auto capture : analysis.captures) {
    InstrRef field =
        build.buildOp(DSL_DEF, {strings.create(capture.name->data)});
    auto fieldValue = field.def()->as<DSLValRef>();
    fieldValue->ty = capture.isOpc ? dsl_ir_opcode_ty : dsl_ir_ref_ty;
    fields.push_back(fieldValue);
  }
  InstrRef pattern = build.buildBodyOp(DSL_IR_PATTERN, patternBody);
  pattern.def()->as<DSLValRef>()->ty = dsl_ir_pattern_ty;
  build.buildYield(dsl_unit);
  auto findField = [&](StringObjRef name) {
    for (auto [index, capture] : Range{analysis.captures}.enumerate())
      if (capture.name->data == name->data)
        return fields[index];
    dyno_unreachable("capture without a field");
  };
  for (StableBlockIterator it{patternBody.begin()}; !it.isEnd();) {
    InstrRef instr = *it++;
    auto patternInsertion = build.changeInsertIt(instr);
    auto patternSource = autoDebugInfo->addWithToken(instr);
    if (auto named = instr.dyn_as<DSLRegexNameInstrRef>()) {
      DSLValRef field = findField(named.getName());
      InstrRef ref = build.buildOp(DSL_REF, {field});
      ref.def()->as<DSLValRef>()->ty = field->ty;
      named.name().replace(ref.def()->fat());
    } else if (auto var = instr.dyn_as<DSLVarInstrRef>()) {
      DSLValRef field = findField(var.getName());
      var.getResult().as<DSLValRef>()->ty = field->ty;
      replaceName(var, field);
    }
  }
  eraseInstr(match);
  return {};
}

ElabResult ElaboratePass::prepareIREmit(DSLIREmitInstrRef emit) {
  BlockRef body = emit.getBody();
  auto &strings = ctx.getStore<StringObj>();
  for (StableBlockIterator it{body.begin()}; !it.isEnd();) {
    auto named = (*it++).dyn_as<DSLRegexNameInstrRef>();
    if (!named)
      continue;
    DSLValue obj = named.getPattern();
    if (!obj.getDefI().isOpc(DSL_IR_PAT_OBJ))
      return ElabError{ElabError::Kind::InvalidIRPattern, named};
    auto insertion = build.changeInsertIt(named);
    auto source = autoDebugInfo->addWithToken(named);
    named.getResult().as<DSLValRef>().replaceAllUsesWith(obj);
    build.buildOp(DSL_LET, {strings.create(named.getName()->data), obj});
    eraseInstr(named);
  }
  return {};
}

} // namespace dyno
