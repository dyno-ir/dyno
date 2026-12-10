#pragma once

#include "dsl/DSLBuilder.h"
#include "dsl/DSLEval.h"
#include "dsl/DSLInstr.h"
#include "dsl/DSLTypeAnalysis.h"
#include "dyno/DestroyMap.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "hw/AutoDebugInfo.h"
#include "support/Queue.h"
#include "support/Result.h"
#include "support/StringRef.h"
#include "support/TempBind.h"
#include "support/TwoLevelSet.h"
#include <optional>

namespace dyno {

class ElaboratePass : public Pass<ElaboratePass> {
  friend class DSLEval;
  struct Work {
    InstrRef instr;
    BlockRef block;
    bool recursive = false;
    unsigned frame = 0;
  };
  struct Instance {
    DSLTypeAnalysis::Substitution types;
    InstrRef anchor = nullref;
  };
  SmallVec<Instance, 8> instances;

  ObjMapVec<DSLTyVar, SmallVec<Work, 2>> tyWaiting;

  struct BlockState {
    enum class Kind { Module, Function, Struct, Instance, Block };
    struct Binding {
      DSLValue visible = nullref;
      DSLValue forward = nullref;
      bool declared = false;
    };

    Kind kind;
    BlockRef owner = nullref;
    unsigned level = 0;
    BlockRef function = nullref;
    unsigned outstanding = 0;
    bool published = false;
    DSLTypeRef retTy = nullref;
    DSLTypeRef expectedRetTy = nullref;
    DSLTyVarRef typeParam = nullref;
    DSLTyRef instanceTy = nullref;
    SmallVec<BlockRef, 4> dependencies = {};
    SmallVec<Work, 2> waiting = {};
    SmallVec<Work, 2> requirements = {};
    TwoLevelMap<StringRef, Binding> bindings = {};
  };
  ObjMapVec<Block, std::optional<BlockState>> blocks;

  friend class RAIIToken<ElaboratePass>;
  SmallVec<BlockRef, 8> scopes;
  void unbind() { blocks[scopes.pop_back_val()]->bindings.clear(); }
  ElabResult declare(StringObjRef name, DSLValue value);
  DSLValue lookup(StringRef name);

  ElabResult prepareTypeExpr(DSLValue value, unsigned level,
                             bool typePosition = true);

  Context &ctx;
  BuilderStack<DSLBuilder> build;
  DSLTypeAnalysis typeAnalysis;
  DSLEval eval;
  TempBindVal<AutoCopyDebugInfoStack> autoDebugInfo;
  Queue<Work> worklist;
  std::optional<ElabError> lastError;
  DestroyMap<Instr> destroyMap;

  ElabResult elaboratePattern(OperandRef pattern);
  void createChildStates(BlockRef block);
  ElabResult checkBinding(DSLBindingInstrRef binding, BlockRef block);
  ElabResult prepareBlock(BlockRef block);
  ElabResult prepareNames(InstrRef instr, BlockRef block);
  void scheduleBlock(BlockRef block);
  ElabResult elaborate(const Work &work);
  ElabResult elaborateOperator(const Work &work);
  ElabResult elaborateSource(const Work &work);
  ElabResult prepareIRMatch(DSLIRMatchInstrRef match);
  ElabResult prepareIREmit(DSLIREmitInstrRef emit);
  ElabResult checkArg(OperandRef arg, DSLTypeRef paramTy, const Work &work);
  ElabResult solveConversion(DSLTypeRef source, DSLTypeRef target,
                             DSLValue input, const Work &work);
  DSLTypeRef applyFrame(const Work &work, DSLTypeRef type);
  void eraseInstr(InstrRef instr);
  void replaceName(InstrRef instr, DSLValue target);
  DSLValue findDeclaration(DSLValue value);
  DSLValue findMember(DSLTypeRef type, StringObjRef name);

  BlockRef findFunction(DSLValue value);
  ElabResult elaborateIf(DSLIfInstrRef branch, const Work &work);
  Result<DSLValue, ElabError> awaitFunction(DSLValue value, const Work &work);
  bool preservesScheme(InstrRef instr);
  ElabResult finishReference(const Work &work, DSLValue target);
  ElabResult instantiate(OperandRef operand, const Work &work);
  ElabResult instantiate(DSLValue generic, DSLTypeRef resultTy,
                         const Work &work, DSLValRef result = nullref);
  bool belongsTo(ArrayRef<BlockRef> group, const Work &work);
  Result<SmallVec<DSLTypeRef, 8>, ElabError>
  retainRequirements(ArrayRef<BlockRef> group);
  void publishGroup(ArrayRef<BlockRef> group, ArrayRef<DSLTypeRef> pendingTys);
  Result<bool, ElabError> finalizeFunctionGroups();

  template <typename T>
  Result<T, ElabError> awaitEvaluation(Result<T, ElabError> result,
                                       const Work &work);

  void notify();
  ElabResult unify(DSLTypeRef lhs, DSLTypeRef rhs);
  ElabResult normalizeInstr(InstrRef instr);
  ElabResult orderTypes(BlockRef block);

public:
  explicit ElaboratePass(Context &ctx)
      : ctx(ctx), build(ctx), typeAnalysis(ctx, build),
        eval(*this, typeAnalysis) {}
  static ElaboratePass make(Context &ctx) { return ElaboratePass{ctx}; }

  void schedule(InstrRef instr, BlockRef block, unsigned frame = 0);
  ElabError waitOn(DSLTyVarRef ref, const Work &work);
  ElabResult runWorklist();
  ElabResult run(BlockRef block);
  bool runPass(BlockRef block) { return bool(run(block)); }
  const std::optional<ElabError> &getError() const { return lastError; }
  DSLTypeAnalysis &getTypeAnalysis() { return typeAnalysis; }
  static constexpr auto runFuncs = mk_tuple(&ElaboratePass::runPass);
};

} // namespace dyno
