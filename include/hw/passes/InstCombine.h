#pragma once

#include "dyno/CFG.h"
#include "dyno/Constant.h"
#include "dyno/Context.h"
#include "dyno/CustomInstr.h"
#include "dyno/DeepCopy.h"
#include "dyno/HierBlockIterator.h"
#include "dyno/IDs.h"
#include "dyno/Instr.h"
#include "dyno/MutInstr.h"
#include "dyno/Obj.h"
#include "dyno/Opcode.h"
#include "dyno/Pass.h"
#include "hw/FlipFlop.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/HWInstr.h"
#include "hw/HWPrinter.h"
#include "hw/HWValue.h"
#include "hw/IDs.h"
#include "hw/LoadStore.h"
#include "hw/Pointer.h"
#include "hw/Register.h"
#include "hw/Wire.h"
#include "hw/analysis/BitAliasAnalysis.h"
#include "hw/analysis/DemandedBits.h"
#include "hw/analysis/KnownBits.h"
#include "hw/analysis/LoopbackAnalysis.h"
#include "hw/analysis/RegisterValue.h"
#include "hw/analysis/SCFTraversal.h"
#include "hw/passes/CommonSubexpressionElimination.h"
#include "hw/passes/FlipFlopInference.h"
#include "op/IDs.h"
#include "op/StructuredControlFlow.h"
#include "support/ArrayRef.h"
#include "support/Bits.h"
#include "support/Debug.h"
#include "support/DenseMap.h"
#include "support/DynBitSet.h"
#include "support/ErrorRecovery.h"
#include "support/MacroUtil.h"
#include "support/Ranges.h"
#include "support/SmallVec.h"
#include "support/TemplateUtil.h"
#include "support/Tuple.h"
#include "support/Utility.h"
#include <algorithm>
#include <concepts>
#include <iterator>
#include <type_traits>
#include <variant>
namespace dyno {

class InstCombinePass : public Pass<InstCombinePass> {
  Context &ctx;

  struct Worklist {
    DenseMap<ObjRef<Instr>, uint32_t> idxs;
    Vec<InstrRef> list;

    void push(InstrRef instr) {
      auto [found, it] = idxs.findOrInsert(instr, list.size());
      if (found)
        return;
      list.emplace_back(instr);
    }
    void emplace_back(InstrRef instr) { return push(instr); }

    InstrRef pop() {
      auto instr = list.pop_back_val();
      idxs.erase(idxs.find(instr));
      return instr;
    }
    InstrRef pop_back_val() { return pop(); }

    void erase(ObjRef<Instr> ref) {
      auto it = idxs.find(ref);
      if (!it)
        return;
      auto idx = it.val();
      idxs.erase(it);
      auto listIt = list.begin() + idx;
      if (list.erase_unordered(listIt)) {
        idxs.find(*listIt).val() = idx;
      }
    }

    InstrRef &operator[](uint32_t i) { return list[i]; }
    const InstrRef &operator[](uint32_t i) const { return list[i]; }
    auto begin() { return list.begin(); }
    auto end() { return list.end(); }
    auto begin() const { return list.begin(); }
    auto end() const { return list.end(); }
    uint32_t size() const { return list.size(); };
    bool empty() const { return list.empty(); }
    void clear() {
      list.clear();
      idxs.clear();
    }

    Worklist() = default;
    // expects unique instrs
    template <typename It> Worklist(Range<It> arr) {
      if constexpr (requires { arr.size(); })
        list.reserve(arr.size());
      for (auto [i, elem] : Range{arr}.enumerate()) {
        list.emplace_back(elem);
        idxs.insert(elem, i);
      }
    }
    // expects unique instrs
    Worklist(SmallVecImpl<InstrRef> &&arr) : list(std::move(arr)) {
      for (auto [i, elem] : Range{list}.enumerate())
        idxs.insert(elem, i);
    }
  };
  Worklist worklist;
  SmallVec<InstrRef, 8> currentMatched;
  SmallVec<OperandRef, 4> currentReplaced;
  ConstantBuilder cbuild;

  // todo: outside of pass
  KnownBitsAnalysis knownBits;
  DemandedBitsAnalysis demandedBits;
  BitAliasAnalysis bitAlias;
  DeriveBitsAnalysis deriveBits;
  LoopbackAnalysis loopbackAnalysis;

  CSEDedupeMap cseMap;

public:
  using TaggedIRef = CustomInstrRef<InstrRef, uint64_t>;

  // this is a bool that contains information on what pattern matched (function)
  struct PatBool {
    const char *function;
    explicit operator bool() { return !!function; }
    PatBool() = default;
    explicit PatBool(const char *function) : function(function) {}

    // allow bool construction only from false
    consteval PatBool(bool b) : function(nullptr) { assert(!b); }
  };

#define PAT_TRUE PatBool{__FUNCTION__}
#define PAT_FALSE PatBool{nullptr}
#define PAT_BOOL(x) ((x) ? PAT_TRUE : PAT_FALSE)

#define PAT_LIST

#define CONFIG_STRUCT_LAMBDA(FIELD, ENUM)                                      \
  FIELD(bool, fuseCommutative, true)                                           \
  FIELD(bool, liftMUX, false)                                                  \
  FIELD(bool, simplifyDeMorgan, true)                                          \
  FIELD(bool, boolExprSimplify, true)                                          \
  FIELD(bool, removeAssumes, false)                                            \
  FIELD(bool, findFlipFlopEnables, false)                                      \
  FIELD(bool, findFlipFlopSyncResets, false)                                   \
  FIELD(bool, muxToOneHotMux, false)                                           \
  FIELD(bool, inferMuxs, false)                                                \
  FIELD(bool, muxToBitwise, false)                                             \
  FIELD(bool, simplifyYieldValues, true)                                       \
  FIELD(bool, inferLatches, false)                                             \
  FIELD(bool, cse, true)                                                       \
  FIELD(bool, cseKeepLoadStoreOrder, true)                                     \
  /* should never have an effect on output IR. debugging only */               \
  FIELD(bool, debugClearCaches, false)
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

  void cfgOldHook(InstrRef old, InstrRef new_) {
    copyDebugInfo(old, new_);
    deleteMatchedInstr(old);
  }

private:
  bool generated(HWInstrRef);

  PatBool knownBitsConstProp(InstrRef instr) {
    auto wire = instr.def(0)->as<WireRef>();
    auto known = knownBits.getKnownBits(wire);
    if (KnownBitsAnalysis::hasKBUnknownBits(known))
      return false;
    assert(known.getNumBits() == wire.getNumBits());
    replaceUses(wire, ctx.getStore<Constant>().findOrInsert(known));
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  void deleteMatchedInstr(InstrRef instr) {
    auto &slot = TaggedIRef{instr}.get();
    if (!slot) {
      slot = 1;
      currentMatched.emplace_back(instr);
    }
  }

  void recomputeAnalysesAtDef(FatDynObjRef<> ref) {
    knownBits.recomputeAt(ref);
    bitAlias.recomputeAt(ref);
  }
  void recomputeAnalysesAtDefs(InstrRef instr) {
    for (auto def : instr.defs())
      recomputeAnalysesAtDef(def->fat());
  }
  void replaceUsesGeneric(FatDynObjRef<InstrDefUse> ref,
                          FatDynObjRef<> newRef) {
    switch (*ref.getType()) {
    case *HW_WIRE:
      return replaceUses(ref.as<WireRef>(), newRef.as<HWValue>());
    case *HW_POINTER:
      return replaceUses(ref.as<PointerRef>(), newRef.as<HWAddress>());
    case *HW_REGISTER:
      return replaceUses(ref.as<RegisterRef>(), newRef.as<RegisterRef>());
    default:
      dyno_unreachable("replace uses not implemented for type");
    }
  }

  void replaceUsesWirePtr(FatDynObjRef<InstrDefUse> ref,
                          FatDynObjRef<> newRef) {
    size_t pos = currentReplaced.size();
    ref->replaceAllUsesWith(newRef, [&](OperandRef ref) {
      cseMap.erase(ref.instr());
      currentReplaced.emplace_back(ref);
    });

    SmallDenseSet<ObjRef<Instr>> deduped;
    auto rng = Range{currentReplaced}.subrange(pos).tf([&](auto op) {
      if (op.instr().getNumDefs() == 1)
        if (auto asW = op.instr().def().template dyn_as<WireRef>()) {
          if (asW.getNumDefs() != 1) {
            dbgs() << "multi def:\n";
            for (auto def : asW.defs())
              dumpInstr(def.instr(), ctx);
            assert(0);
          }
        }
      return op.instr();
    });
    for (auto e : rng)
      deduped.findOrInsert(e);
    for (auto instr : Range{deduped}.resolve(ctx)) {
      if (TaggedIRef{instr}.get())
        continue;
      // fixme: recomputing analyses twice
      recomputeAnalysesAtDefs(instr);
      auto repl = cseMap.findOrInsertCFG(
          instr,
          // fixme: old hook debug info is correct one, but also gets pattern
          // debug info. actually maybe not, jsut currentReplaced?
          CallableRef{this, &BindMethod<&InstCombinePass::cfgOldHook>::fv},
          CallableRef{this,
                      &BindMethod<&InstCombinePass::replaceUsesGeneric>::fv},
          true);
      // if (repl)
      //   TaggedIRef{repl}.get() = 0;
    }
  }

  void replaceUses(WireRef wire, HWValue newVal) {
    // todo: if we always defer this until new instr is done we can possibly
    // just recomputeAnalysesForDef(wire) rather than all replaced. same for
    // pointer version below
    assert(newVal.getNumBits() == wire.getNumBits());
    knownBits.replaceAt(wire, newVal);
    bitAlias.replaceAt(wire, newVal);

    replaceUsesWirePtr(wire, newVal);
  }
  void replaceUses(RegisterRef oldR, RegisterRef newR) {
    auto &regNameInfo = ctx.getCtx<HWDialectContext>().regNameInfo;
    regNameInfo.copyNames(oldR, newR);
    oldR.replaceAllUsesWith(newR,
                            [&](OperandRef ref) { cseMap.erase(ref.instr()); });
  }
  void replaceUses(PointerRef pointer, HWAddress newVal) {
    replaceUsesWirePtr(pointer, newVal);
  }
#define replaceAllUsesWith static_assert(0, "use this->replaceUses")

  void replaceUse(OperandRef ref, HWValue newVal) {
    assert(newVal.getNumBits() == ref->as<HWValue>().getNumBits());
    if (auto asWire = ref->dyn_as<WireRef>()) {
      knownBits.replaceAt(asWire, newVal);
      bitAlias.replaceAt(asWire, newVal);
    }
    cseMap.erase(ref.instr());

    ref.replace(newVal);
    currentReplaced.emplace_back(ref);

    recomputeAnalysesAtDefs(ref.instr());
  }

  void copyDebugInfo(ObjRef<Instr> old, ObjRef<Instr> new_) {
    ctx.getCtx<CoreDialectContext>().instrSourceLocInfo.copyDebugInfo(old,
                                                                      new_);
  }

  OperandRef getLoopbackVal(LoopbackFrag &frag) {
    auto loopbackEn = ctx.resolve(frag.instr).operand(frag.operandIdx);
    assert(loopbackEn.instr().isOpc(HW_ONEHOT_MUX));
    auto loopbackVal = loopbackEn + 1;
    return loopbackVal;
  }

  void makeLoopbackUseDontCare(LoopbackFrag &frag) {
    // replace loopback value with dont care in loopback MUX
    // loopback makes sure this MUX is exclusively used by us, so safe.
    auto loopbackEn = ctx.resolve(frag.instr).operand(frag.operandIdx);
    assert(loopbackEn.instr().isOpc(HW_ONEHOT_MUX));
    auto loopbackVal = loopbackEn + 1;
    HWInstrBuilder build{ctx, loopbackEn.instr()};
    // set bits that we handle via ff en or rst to x
    auto oldVal = loopbackVal->as<HWValue>();
    assert(frag.srcAddr + frag.len <= *oldVal.getNumBits());
    auto newVal =
        build.buildInsert(oldVal, cbuild.undef(frag.len).get(), frag.srcAddr);
    replaceUse(loopbackVal, newVal);
  }

  PatBool findFlipFlopEnables(FlipFlopIRef instr) {
    if (!config.findFlipFlopEnables)
      return false;
    auto use = instr.q().getSingleUse();

    HWValue qVal;
    int64_t qOffs = 0;
    while (1) {
      if (!use)
        return false;
      auto useInstr = use->instr();
      switch (*useInstr.getDialectOpcode()) {
      case *HW_STORE: {
        auto store = useInstr.as<StoreIRef>();
        if (!store.isConstantOffs())
          return false;
        qOffs += store.getBase();

        auto load = store.reg().iref().getSingleLoad();
        if (!load || !load.as<LoadIRef>().isConstantOffs())
          return false;
        qVal = load.as<LoadIRef>().value();
        qOffs -= load.as<LoadIRef>().getBase();
        break;
      }
      case *HW_CONCAT: {
        qOffs += Range{*use + 1, *use->instr().end()}
                     .as<HWValue>()
                     .tf([](HWValue val) { return *val.getNumBits(); })
                     .sum();
        use = useInstr.def()->as<WireRef>().getSingleUse();
        continue;
      }

      default:
        // todo: for netlists, run with ff.q() directly
        return false;
      }
      break;
    }

    auto part = loopbackAnalysis.get(instr.d(), qVal, qOffs);
    if (Range{part.frags}.all(
            [](auto frag) { return !frag || frag.size() == 0; }))
      return false;

    HWInstrBuilder build{ctx, instr};
    OperandVec<HWValue> concat(ctx, 1, part.frags.size());
    concat.emplace_back(instr.q());

    for (auto &frag : part.frags) {
      HWValue fragInit =
          instr.initValue()
              ? build.buildSplice(instr.initValue(), frag.len, frag.dstAddr)
              : nullref;
      auto fragRsts =
          instr.rsts().tf([&](auto pair) -> std::pair<HWValue, HWValue> {
            auto [en, val] = pair;
            val = build.buildSplice(val, frag.len, frag.dstAddr);
            return {en, val};
          });

      HWValue d = build.buildSplice(instr.d(), frag.len, frag.dstAddr);
      HWValue en = instr.clkEnRaw();

      if (frag) {
        if (frag.size() == 0) {
          // loopback always active. todo: delete FF here or somewhere else
          // assuming no initval/rst behavior.
          en = ConstantRef::fromBool(false);
        } else {
          auto newEn = build.buildOr(Range{frag}.tf([&](auto pair) {
            auto ref = ctx.resolve(pair.first);
            return pair.second ? build.buildNot(ref) : ref;
          }));
          en = build.buildAnd(InitListRange{en, newEn});
          makeLoopbackUseDontCare(frag);
        }
      }

      auto val = build.buildFlipFlop(instr.clk(), d, en, fragRsts,
                                     instr.isOpc(HW_FLIP_FLOP_SRST), fragInit);
      concat.emplace_back(val);
    }
    concat.others().do_reverse();

    instr.def().replace(FatDynObjRef<>{nullref});
    deleteMatchedInstr(instr);
    if (concat.getNumOthers() == 1)
      replaceUses(concat[0].as<WireRef>(), concat[1]);
    else
      build.buildConcat(std::move(concat));
    return PAT_TRUE;
  }

  template <typename RefT> PatBool findFFLatchResets(RefT instr) {
    if (!config.findFlipFlopSyncResets)
      return PAT_FALSE;
    // fixme, to avoid looping. To relax this we need to prove an inferred reset
    // actually optimizes out the reset logic via assume. (todo: relax)
    if (!instr.rsts().empty())
      return PAT_FALSE;
    if constexpr (std::is_same_v<RefT, FlipFlopIRef>) {
      // if there's a clock en already we'd have to add `en &&` to any newly
      // inferred rst x. doable but better not create more logic, instead run
      // rst inference first.
      if (instr.hasClkEn())
        return PAT_FALSE;
      // already has async resets
      if (instr.isOpc(HW_FLIP_FLOP) && !instr.rsts().empty())
        return PAT_FALSE;
    }

    auto part = loopbackAnalysis.get(instr.d(), nullref);

    assert(!instr.d().template is<WireRef>() ||
           instr.d().template as<WireRef>().getNumDefs() == 1);

    if (Range{part.frags}.all(
            [](auto frag) { return !frag || frag.size() == 0; }))
      return PAT_FALSE;

    HWInstrBuilderStack build{ctx, instr};
    OperandVec<HWValue> concat(ctx, 1, part.frags.size());
    concat.emplace_back(instr.q());

    // First pass to extract reset values
    for (auto &frag : part.frags) {
      HWValue fragInit =
          instr.initValue()
              ? build.buildSplice(instr.initValue(), frag.len, frag.dstAddr)
              : nullref;

      HWValue d = build.buildSplice(instr.d(), frag.len, frag.dstAddr);
      SmallVec<std::pair<HWValue, HWValue>, 4> rsts(instr.rsts());

      if (frag && frag.size() != 0 /*todo: allow empty*/) {
        auto loopbackVal = getLoopbackVal(frag);
        auto rstVal =
            knownBits.getKnownBits(loopbackVal->template as<HWValue>());
        BigInt::rangeSelectOp4S(rstVal, rstVal, frag.srcAddr, frag.len);
        assert(!KnownBitsAnalysis::hasKBUnknownBits(rstVal) &&
               "find reset logic bug");

        auto &rst = rsts.emplace_back(
            frag.size() == 0
                ? ConstantRef::fromBool(true)
                : build.buildAnd(Range{frag}.transform([&](size_t, auto pair) {
                    auto ref = ctx.resolve(pair.first);
                    return pair.second ? ref : build.buildNot(ref);
                  })),
            ctx.getStore<Constant>().findOrInsert(rstVal));

        if constexpr (std::is_same_v<RefT, LatchIRef>)
          rst.first = build.buildAnd(rst.first, instr.en());
      }
      HWValue val;
      if constexpr (std::is_same_v<RefT, FlipFlopIRef>)
        val = build.buildFlipFlop(instr.clk(), d, instr.clkEnRaw(), Range{rsts},
                                  true, fragInit);
      else
        val = build.buildLatch(d, instr.en(), Range{rsts}, fragInit);

      concat.emplace_back(val);
    }

    // Second pass to make reset value constants 'x. Same frag might get used
    // twice, so do this after reading reset values.
    for (auto &frag : part.frags)
      if (frag && frag.size() != 0 /*todo: allow empty*/)
        makeLoopbackUseDontCare(frag);

    concat.others().do_reverse();

    instr.def().replace(FatDynObjRef<>{nullref});
    deleteMatchedInstr(instr);
    if (concat.getNumOthers() == 1)
      replaceUses(concat[0].as<WireRef>(), concat[1]);
    else
      build.buildConcat(std::move(concat));

    return PAT_TRUE;
  }

  PatBool inferLatch(InstrRef instr) {
    if (!config.inferLatches)
      return false;

    // runs either on store (infer latch) or existing latch (refine en)
    StoreIRef store = nullref;
    LatchIRef latch = nullref;
    HWValue enVal = nullref;
    HWValue dVal;
    if (instr.is<StoreIRef>()) {
      store = instr.as<StoreIRef>();
      dVal = store.value();
    } else if (instr.is<LatchIRef>()) {
      latch = instr.as<LatchIRef>();
      auto defW = latch.def()->as<WireRef>();
      if (defW.getNumUses() != 1)
        return false;
      store = defW.getSingleUse()->instr().as<StoreIRef>();
      if (!store)
        return false;
      dVal = latch.d();
      enVal = latch.en();
    } else
      dyno_unreachable("expected store or latch");

    if (store.reg().getNumUses() != 2)
      return false;

    auto loadInstr = store.reg().iref().getSingleLoad();
    if (!loadInstr)
      return false;
    auto load = loadInstr.as<LoadIRef>();
    if (load.parentProc(ctx) != store.parentProc(ctx))
      return false;

    Defer _{[old = loopbackAnalysis.config, this] {
      loopbackAnalysis.config = old;
    }};
    if (instr.is<StoreIRef>())
      loopbackAnalysis.config.considerMultiUsed = true;

    auto part = loopbackAnalysis.get(dVal, load.value());
    if (Range{part.frags}.all(
            [](auto frag) { return !frag || frag.size() == 0; }))
      return false;

    HWInstrBuilder build{ctx, instr};
    OtherVec<HWValue> concat(ctx, 1, part.frags.size());

    auto regInitValPtr =
        ctx.getCtx<HWDialectContext>().regResetValue.find(store.reg());
    HWValue initVal =
        regInitValPtr ? ctx.resolve(*regInitValPtr).as<HWValue>() : nullref;

    for (auto &frag : part.frags) {
      HWValue fragInit =
          initVal ? build.buildSplice(initVal, frag.len, frag.dstAddr)
                  : nullref;
      SmallVec<std::pair<HWValue, HWValue>, 4> fragRsts;
      if (latch) {
        fragRsts =
            latch.rsts().tf([&](auto pair) -> std::pair<HWValue, HWValue> {
              auto [en, val] = pair;
              val = build.buildSplice(val, frag.len, frag.dstAddr);
              return {en, val};
            });
      }

      HWValue d = build.buildSplice(dVal, frag.len, frag.dstAddr);
      HWValue q;

      // no loopback
      if (!frag) {
        if (instr.is<StoreIRef>()) {
          q = d; // no loopback -> no latch for this frag (would be an always
                 // en=1 latch)
        } else {
          // no new loopback, just keep existing en
          d = build.buildLatch(d, enVal, Range{fragRsts}, fragInit);
        }
      }
      // always on loopback
      else if (frag.size() == 0) {
        if (instr.is<StoreIRef>()) {
          q = d; // the value equals itself. todo: skip the store?
        } else {
          // never enabled but can set/rst via init and rst vals
          d = build.buildLatch(d, ConstantRef::fromBool(0), Range{fragRsts},
                               fragInit);
        }
      } else {
        auto newEn = build.buildOr(Range{frag}.tf([&](auto pair) {
          auto ref = ctx.resolve(pair.first);
          return pair.second ? build.buildNot(ref) : ref;
        }));
        if (enVal)
          newEn = build.buildAnd(enVal, newEn);
        if (!frag.isUsedElsewhere)
          makeLoopbackUseDontCare(frag);
        d = build.buildLatch(d, newEn, Range{fragRsts}, fragInit);
      }

      concat.emplace_back(d);
    }
    concat.others().do_reverse();

    if (instr.is<StoreIRef>()) {
      replaceUse(store.other(0), build.buildConcat(std::move(concat)));
    } else {
      replaceUses(latch.def()->as<WireRef>(),
                  build.buildConcat(std::move(concat)));
      deleteMatchedInstr(latch);
    }
    return PAT_TRUE;
  }

  PatBool simplifyFlipFlopResets(FlipFlopIRef instr) {
    auto compare = [](auto lhs, auto rhs) {
      auto lhsV = std::get<0>(lhs);
      auto rhsV = std::get<0>(rhs);
      return HWInstrBuilder::onehotMuxOperandOrder(lhsV, rhsV);
    };

    HWInstrBuilder build{ctx, instr};
    auto rebuild = [&](MutArrayRef<std::tuple<HWValue, HWValue>> rstVals) {
      auto ib =
          build.buildInstrRaw(instr.getDialectOpcode(),
                              1 + FlipFlopIRef::numBaseOperands +
                                  rstVals.size() * 2 + !!instr.initValue());
      ib.addRef(instr.def()->fat()).other();
      instr.def().replace(FatDynObjRef{nullref});
      ib.addRefs(instr.others()
                     .subrange(0, FlipFlopIRef::numBaseOperands)
                     .as<HWValue>());
      Range{rstVals}.sort(compare);
      for (auto [rstEn, rstVal] : rstVals)
        ib.addRef(rstEn).addRef(rstVal);
      if (instr.initValue())
        ib.addRef(instr.initValue());
      deleteMatchedInstr(instr);
    };

    if (!instr.rsts().is_sorted(compare)) {
      SmallVec<std::tuple<HWValue, HWValue>, 4> rstVals(instr.rsts());
      rebuild(rstVals);
      return PAT_TRUE;
    }

    SmallDenseMap<DynObjRef, SmallVec<uint32_t, 2>, 4> map;
    for (auto [i, pair] : Range{instr.rsts()}.enumerate()) {
      if (auto asConst = std::get<0>(pair).dyn_as<ConstantRef>();
          asConst && asConst.valueEquals(0))
        continue;
      map[std::get<1>(pair)].emplace_back(i);
    }
    if (map.size() == instr.numRsts())
      return false;

    SmallVec<std::tuple<HWValue, HWValue>, 4> rstVals;
    for (auto [val, idxs] : map) {
      auto sel = instr.rstRaw(idxs.front());
      for (auto other : Range{idxs}.drop_front()) {
        sel = build.buildOr(sel, instr.rstRaw(other));
      }
      rstVals.emplace_back(sel, ctx.resolve(val));
    }
    rebuild(rstVals);
    return PAT_TRUE;
  }

  PatBool simplifyFlipFlopEnable(FlipFlopIRef instr) {
    // constant zero enable
    // could still be used as latch with multiple
    // rests (or change state away from init with single)
    if (instr.numRsts() == 0)
      if (auto c = instr.clkEnRaw().dyn_as<ConstantRef>();
          c && c.valueEquals(0)) {
        auto w = instr.def()->as<WireRef>();
        // todo: init val
        replaceUses(w, cbuild.undef(*w.getNumBits()).get());
        deleteMatchedInstr(instr);
        return PAT_TRUE;
      }

    auto d = instr.d().dyn_as<WireRef>();
    if (!d)
      return false;

    HWInstrBuilder build{ctx, instr};
    auto rebuildWithEn = [&](HWValue newEn) {
      assert(newEn.getNumBits() == 1);
      newEn = build.buildAnd(newEn, instr.clkEnRaw());
      auto d = instr.d();

      auto ib =
          build.buildInstrRaw(instr.getDialectOpcode(), instr.getNumOperands());
      ib.addRef(instr.def()->fat()).other();
      instr.def().replace(FatDynObjRef{nullref});
      ib.addRef(instr.clk());
      ib.addRef(d);
      ib.addRef(newEn);
      ib.addRefs(
          instr.others().subrange(FlipFlopIRef::numBaseOperands).as<HWValue>());
      deleteMatchedInstr(instr);
    };

    RegisterIRef qReg = nullref;
    for (auto use : instr.q().uses()) {
      if (auto asSt = use.instr().dyn_as<StoreIRef>();
          asSt && !asSt.isOpc(HW_STORE_DEFER) &&
          asSt.reg().iref().getSingleStore()) {
        // not valid with full control flow, assuming there's no flip flops
        // while there's stil control flow.
        qReg = asSt.reg().iref();
      }
    }

    // simple enable inference, more complex in findFlipFlopEnables (via
    // loopback analysis)
    if (d.getDefI().isOpc(HW_MUX)) {
      auto mux = d.getDefI();

      auto range = mux.others().drop_front().as<HWValue>();

      // try plain wire loopback, then register loopback
      auto idx = range.find(instr.q()) - range.begin();
      if (qReg && idx == range.size()) {
        idx = range.find_if([&](auto val) {
          return FlipFlopInferencePass::isQLoad(qReg, val);
        }) - range.begin();
      }
      if (idx == range.size())
        return false;
      HWValue val = mux.other(0)->dyn_as<WireRef>();
      if (!val)
        return false;
      if (idx == 0)
        val = build.buildNot(val);
      rebuildWithEn(val);
      return PAT_TRUE;
    }

    if (d.getDefI().isOpc(HW_ONEHOT_MUX)) {
      auto mux = d.getDefI();

      auto range = mux.others().step(2).as<HWValue>();

      // try plain wire loopback, then register loopback
      auto idx = range.find(instr.q()) - range.begin();
      if (qReg && idx == range.size()) {
        idx = range.find_if([&](auto val) {
          return FlipFlopInferencePass::isQLoad(qReg, val);
        }) - range.begin();
      }
      if (idx == range.size())
        return false;
      auto val = mux.other(2 * idx)->as<WireRef>();
      if (!val)
        return false;
      rebuildWithEn(build.buildNot(val));
      return PAT_TRUE;
    }

    return false;
  }

  // Helper function for derived bits, try to replace root or its exclusive
  // dependencies with derived known values.
  bool boolExprSimplifySub(OperandRef root) {
    if (!root->is<WireRef>())
      return false;
    SmallVec<OperandRef, 16> stack{root};
    bool change = false;
    while (!stack.empty()) {
      auto ref = stack.pop_back_val();
      auto wire = ref->as<WireRef>();

      bool singleUse = wire.getNumUses() == 1;

      auto known = deriveBits.knownBits.getKnownBits(wire);
      assert(known.getNumBits() == wire.getNumBits());
      if (!known.getIs4S()) {
        DYNO_DBG({
          dbgs() << "boolExprSimplifySub:\nreplacing ";
          dumpObj(ref->fat());
          dbgs() << " in ";
          dumpInstr(ref.instr(), ctx);
        })
        replaceUse(ref, ConstantBuilder{ctx.getStore<Constant>()}
                            .val(std::move(known))
                            .get());
        change = true;
      }

      auto instr = wire.getDefI();
      if (!singleUse || instr.getNumDefs() != 1 ||
          // todo: instr type bits
          instr.isOpc(OP_IF, OP_SWITCH, OP_WHILE, OP_FOR, OP_DO_WHILE, OP_CALL,
                      HW_INSTANCE))
        continue;

      for (auto op : instr.others()) {
        if (op->is<WireRef>()) {
          assert(op->as<WireRef>().getNumDefs() == 1);
          stack.emplace_back(op);
        }
      }
    }
    return change;
  }

  // Optimize and/or operands under assumption all other operands are 1/0
  // respectively.
  PatBool boolExprSimplify(InstrRef instr) {
    if (!config.boolExprSimplify)
      return false;

    HWInstrBuilder build{ctx, instr};
    assert(instr.isOpc(OP_AND, OP_OR) &&
           instr.def(0)->as<WireRef>().getNumBits() == 1);

    if (instr.getNumOperands() > 16)
      return false;
    if (!instr.others().all([](auto o) { return o.template is<WireRef>(); }))
      return false;

    auto trueV = instr.isOpc(OP_AND) ? true : false;

    bool change = false;

    assert(deriveBits.knownBits.cache.raw().empty());

    for (auto op : instr.others()) {
      bool contradiction = false;
      for (auto other : instr.others()) {
        if (other.getNum() == op.getNum())
          continue;
        contradiction |= !deriveBits.propKnownValueUp(
            other->as<WireRef>(), ConstantRef::fromBool(trueV));
        if (contradiction)
          break;
      }

      auto known = deriveBits.knownBits.getKnownBits(op->as<HWValue>());
      Defer defer{[&]() { deriveBits.clearCache(); }};

      // contradiction setting all other operands, or operand is known and short
      // circuits -> whole instr is known
      if (contradiction || known.valueEquals(!trueV)) {
        DYNO_DBG({
          auto num = op - op.instr().other_begin();
          std::print(dbgs(), "boolExprSimplify: contradict={}, num={}\n",
                     contradiction, num);
        })
        replaceUses(instr.def(0)->as<WireRef>(), ConstantRef::fromBool(!trueV));
        deleteMatchedInstr(instr);
        return PAT_TRUE;
      } //  operand is known but not short circuit -> delete
      else if (known.valueEquals(trueV)) {
        auto newV = build.buildCommutative(
            instr.getDialectOpcode(),
            instr.others()
                .filter([&](auto x) { return x.getNum() != op.getNum(); })
                .deref()
                .as<HWValue>());
        replaceUses(instr.def(0)->as<WireRef>(), newV);
        deleteMatchedInstr(instr);
        return PAT_TRUE;
      } else {
        change |= boolExprSimplifySub(op);
      }
    }
    currentMatched.emplace_back(instr);
    return PAT_BOOL(change);
  }

  PatBool simplifyAssume(InstrRef instr) {
    if (config.removeAssumes) {
      replaceUses(instr.def()->as<WireRef>(), instr.other(0)->as<HWValue>());
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    if (!instr.other(0)->is<WireRef>() || !instr.other(1)->is<WireRef>())
      return false;
    auto given = instr.other(1)->as<WireRef>();
    assert(given.getNumBits() == 1);
    auto contradict =
        !deriveBits.propKnownValueUp(given, BigInt::fromU64(1, 1));
    if (contradict) {
      replaceUses(instr.def()->as<WireRef>(),
                  cbuild.undef(*instr.def()->as<WireRef>().getNumBits()).get());
      deleteMatchedInstr(instr);
      deriveBits.clearCache();
      return PAT_TRUE;
    }

    auto rv = boolExprSimplifySub(instr.other(0));
    deriveBits.clearCache();
    if (rv)
      currentMatched.emplace_back(instr);
    return PAT_BOOL(rv);
  }

  PatBool simplifyFlipFlopCtrl(FlipFlopIRef instr) {
    // en can assume !rst
    // data can assume en, !rst

    for (auto [rstEn, rstVal] : instr.rsts()) {
      if (auto enAsWire = rstEn.dyn_as<WireRef>())
        // ignore contradict for now. there could in theory be contradicting
        // resets, then we should run with each of them turned on separately
        deriveBits.propKnownValueUp(enAsWire, BigInt::fromU32(false, 1));
    }

    bool change = false;

    change |= boolExprSimplifySub(instr.clkEnRawOp());

    if (auto clkEnWire = instr.clkEnRaw().dyn_as<WireRef>()) {
      // assume clkEn true for rest
      if (!change)
        deriveBits.propKnownValueUp(clkEnWire, BigInt::fromU32(true, 1));
    }

    change |= boolExprSimplifySub(instr.dOp());

    deriveBits.clearCache();

    if (change)
      currentMatched.emplace_back(instr);

    return PAT_BOOL(change);
  }

  PatBool optimizeOneHotMuxUndef(InstrRef instr) {
    uint32_t idx;
    for (auto [sel, val] : Range{instr.others()}.pairwise()) {
      if (auto asConst = val->dyn_as<ConstantRef>()) {
        if (asConst.allBitsUndef()) {
          idx = sel.getNum();
          goto found;
        }
      }
    }
    return false;
  found:;

    HWInstrBuilder build{ctx, instr};
    auto val = build.buildNot(instr.operand(idx)->as<HWValue>());

    auto range =
        instr.others()
            .pairwise()
            .filter([&](auto pair) { return pair.first.getNum() != idx; })
            .transform([&](size_t, auto pair) {
              auto newCond =
                  build.buildAssume(pair.first->template as<HWValue>(), val);
              return std::make_pair(newCond,
                                    pair.second->template as<HWValue>());
            });
    SmallVec<std::pair<HWValue, HWValue>, 32> cases;
    cases.reserve(instr.getNumOthers() / 2 - 1);
    cases.push_back_range(range);
    replaceUses(instr.def()->as<WireRef>(), build.buildOneHotMux(cases));
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool mergeOneHotMux(InstrRef root) {
    SmallVec<std::pair<InstrRef, HWValue>, 4> stack{{root, nullref}};
    SmallVec<std::pair<HWValue, HWValue>, 32> cases;
    auto oldDefW = root.def(0)->as<WireRef>();

    HWInstrBuilder build{ctx, root};

    bool change = false;
    while (!stack.empty()) {
      auto [instr, prefix] = stack.pop_back_val();

      for (auto [sel, val] : instr.others().pairwise()) {
        if (auto asWire = val->dyn_as<WireRef>()) {
          auto defI = asWire.getSingleDef()->instr();
          if (defI.isOpc(HW_ONEHOT_MUX) && asWire.hasSingleUse()) {
            auto newPrefix = prefix ? build.buildAnd(prefix, sel->as<HWValue>())
                                    : sel->as<HWValue>();
            stack.emplace_back(defI, newPrefix);
            deleteMatchedInstr(defI);
            change = true;
            continue;
          }
        }

        auto selPrefixed = sel->as<HWValue>();
        if (prefix)
          selPrefixed = build.buildAnd(prefix, selPrefixed);
        cases.emplace_back(selPrefixed, val->as<HWValue>());
        continue;
      }
    }
    if (!change)
      return false;

    auto newVal = build.buildOneHotMux(cases);
    replaceUses(oldDefW, newVal);
    deleteMatchedInstr(root);
    return PAT_TRUE;
  }

  PatBool optimizeOneHotMux(InstrRef instr) {
    auto defW = instr.def()->as<WireRef>();
    // hash to find duplicates
    SmallDenseMap<DynObjRef, SmallVec<uint32_t, 2>, 16> map;
    for (auto [sel, val] : Range{instr.others()}.pairwise()) {
      // check if select is known
      auto known = knownBits.getKnownBits(sel->as<HWValue>());
      if (known.valueEquals(1)) {
        // found a one entry, remove the instr
        replaceUses(defW, val->as<HWValue>());
        deleteMatchedInstr(instr);
        return PAT_TRUE;
      } else if (known.valueEquals(0)) {
        continue;
      }

      map[val->thin()].emplace_back(sel.getNum());
    }
    if (map.size() == instr.getNumOthers() / 2)
      return false;

    HWInstrBuilder build{ctx, instr};
    SmallVec<std::pair<HWValue, HWValue>, 16> entries;

    for (auto [val, selIdxs] : map) {
      auto rng = Range{selIdxs}.transform([&](size_t, uint32_t idx) {
        return instr.operand(idx)->as<HWValue>();
      });
      auto mergedSel = build.buildOr(rng);
      entries.emplace_back(mergedSel, ctx.resolve(val));
    }

    if (entries.empty()) {
      replaceUses(defW, cbuild.undef(*defW.getNumBits()).get());
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    HWValue newVal = build.buildOneHotMux(entries);
    replaceUses(defW, newVal);
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool reduceBitWidth(InstrRef instr) {
    // todo: this only handles a leading bits known region. should be
    // generalized to arbitrary regions.
    // todo: div and mod?
    uint32_t minLeading = UINT32_MAX;
    uint32_t sumLeading = 0;
    uint32_t absorbedLeading = 0;

    WireRef outWire = instr.def(0)->as<WireRef>();
    uint32_t originalBits = *outWire.getNumBits();

    SmallVec<BigInt, 4> bigInts;
    BigInt addBound =
        BigInt::fromU32(0, originalBits + clog2(instr.getNumOthers()));

    auto demanded = demandedBits.getDemandedBits(instr.def(0)->as<WireRef>());
    assert(demanded.getNumBits() == originalBits);
    auto numNonDemanded = BigInt::leadingZeros(demanded);
    bool reduceViaOutputs = numNonDemanded != 0;
    bool reduceViaInputs = true;

    auto dontCareBitsToZero = [](BigInt &val) {
      auto mask =
          BigInt::bitsExactEqual4S(val, PatBigInt::undef(val.getNumBits()));
      val &= ~mask;
    };
    auto dontCareBitsToOne = [](BigInt &val) {
      auto mask =
          BigInt::bitsExactEqual4S(val, PatBigInt::undef(val.getNumBits()));
      val |= mask;
    };

    auto combineLeading = [&](BigInt &known) {
      switch (*instr.getDialectOpcode()) {
      case *OP_ADD: {
        dontCareBitsToZero(known);
        uint32_t activeBits = originalBits - BigInt::leadingZeros4SExact(known);

        BigInt operandBound;
        BigInt::resizeOp(operandBound, PatBigInt(activeBits, 0b11),
                         addBound.getNumBits());
        BigInt::addOp(addBound, addBound, operandBound);
        uint32_t sumWidth =
            addBound.getNumBits() - BigInt::leadingZeros(addBound);
        minLeading = originalBits - std::clamp(sumWidth, 1u, originalBits);
        return minLeading != 0;
      }

      case *OP_MUL: {
        dontCareBitsToZero(known);
        auto newLeading = BigInt::leadingZeros4SExact(known);
        if (newLeading <= 1)
          return false;
        sumLeading += newLeading;
        auto fullBits = (instr.getNumOthers() * originalBits);
        minLeading = originalBits - (fullBits - sumLeading);
        if (originalBits < (fullBits - sumLeading))
          minLeading = 0;
        break;
      }
      case *OP_AND:
      case *OP_OR:
      case *OP_XOR: {
        uint32_t newAbsorbed = 0;
        if (instr.isOpc(OP_AND)) {
          dontCareBitsToZero(known);
          newAbsorbed = BigInt::leadingBits4SExact(known, FourState::S0);
        } else if (instr.isOpc(OP_OR)) {
          dontCareBitsToOne(known);
          newAbsorbed = BigInt::leadingBits4SExact(known, FourState::S1);
        }

        absorbedLeading = std::max(absorbedLeading, newAbsorbed);
        auto newLeading = BigInt::leadingNonUnk(known);
        // we can't early abort and/or because later operands might absorb
        if (newLeading == 0 && !instr.isOpc(OP_AND, OP_OR))
          return false;
        minLeading =
            std::max(absorbedLeading, std::min(minLeading, newLeading));
        break;
      }
      }
      return true;
    };

    for (auto op : instr.others()) {
      auto known = knownBits.getKnownBits(op->as<HWValue>());
      assert(known.getNumBits() == originalBits);

      bool cont = combineLeading(known);
      if (!cont) {
        reduceViaInputs = false;
        break;
      }

      bigInts.emplace_back(known);
    }

    if (minLeading == 0)
      reduceViaInputs = false;

    if (!reduceViaInputs && !reduceViaOutputs)
      return false;

    uint32_t activeBits =
        originalBits -
        std::max(numNonDemanded, reduceViaInputs ? minLeading : 0);
    activeBits = std::max(activeBits, 1u);
    if (activeBits == originalBits)
      return false;
    assert(activeBits < originalBits);

    bool sign = false;

    HWInstrBuilder build{ctx};
    build.setInsertPoint(instr);
    auto newVal = build.buildCommutative(
        instr.getDialectOpcode(),
        instr.others().transform([&](size_t, OperandRef ref) {
          return build.buildTrunc(activeBits, ref->as<HWValue>());
        }));

    build.setInsertPoint(instr);

    if (instr.isOpc(OP_AND, OP_OR, OP_XOR) && reduceViaInputs) {
      for (auto &bigInt : bigInts) {
        BigInt::rangeSelectOp4S(bigInt, bigInt, activeBits,
                                originalBits - activeBits);
      }
      void (*func)(BigInt &, const BigInt &, const BigInt &);
      switch (*instr.getDialectOpcode()) {
      case *OP_AND:
        func = BigInt::andOp4S<BigInt, BigInt>;
        break;
      case *OP_OR:
        func = BigInt::orOp4S<BigInt, BigInt>;
        break;
      case *OP_XOR:
        func = BigInt::xorOp4S<BigInt, BigInt>;
        break;
      default:
        dyno_unreachable("unknown opcode");
      }
      BigInt::reduce(bigInts[0], Range{bigInts}.drop_front(), func);
      build.buildInstrRaw(HW_CONCAT, 3)
          .addRef(outWire)
          .other()
          .addRef(cbuild.val(bigInts[0]).get())
          .addRef(newVal);
    } else {
      DialectOpcode opc;
      if (reduceViaInputs)
        opc = sign ? OP_SEXT : OP_ZEXT;
      else
        opc = OP_ANYEXT;
      assert(*outWire->numBits >= *newVal.getNumBits());
      build.buildInstrRaw(opc, 2).addRef(outWire).other().addRef(newVal);
    }

    // instr.def(0).replace(FatDynObjRef<>{nullref});
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool liftMUX(InstrRef instr) {
    if (!config.liftMUX)
      return false;
    auto selV = instr.other(0)->as<HWValue>();
    auto trueV = instr.other(1)->as<HWValue>();
    auto falseV = instr.other(2)->as<HWValue>();

    auto bits = *trueV.getNumBits();

    auto trueRepr = bitAlias.getReprAliases(trueV);
    auto falseRepr = bitAlias.getReprAliases(falseV);

    // auto diffs =
    //     diffRegisterValues(std::to_array({&trueRepr, &falseRepr}), false,
    //     true);

    SmallVec<HWValue, 8> outFrags;

    HWInstrBuilder build{ctx, instr};

    // do not change if no differences or if everything different
    // if (diffs.size() == 1 && diffs.front().addr() == 0 &&
    //    diffs.front().len() == bits)
    //  return false;

    auto seams =
        regValueFindCommonSeams(std::to_array({&trueRepr, &falseRepr}));
    assert(seams.size() >= 2);
    if (seams.size() == 2)
      return false;

    auto handle = [&](uint32_t addr, uint32_t len) {
      auto fragV = build.buildMux(selV, trueRepr.get(build, addr, len, false),
                                  falseRepr.get(build, addr, len, false));
      outFrags.emplace_back(fragV);
    };

    uint32_t last = 0;
    for (auto seam : Range{seams}.drop_front()) {
      auto len = seam - last;
      assert(len != 0);
      handle(last, len);
      last = seam;
    }
    if (auto len = bits - last)
      handle(last, len);

    std::reverse(outFrags.begin(), outFrags.end());
    auto out = build.buildConcat(outFrags);
    replaceUses(instr.def(0)->as<WireRef>(), out);
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool liftOneHotMUX(InstrRef instr) {
    if (!config.liftMUX)
      return false;

    // todo: remove when regular MUX version retired
    SmallVec<RegisterValue *, 16> reprsPtrs(reserve_tag,
                                            instr.getNumOthers() / 2);
    SmallVec<RegisterValue, 16> reprs(reserve_tag, instr.getNumOthers() / 2);
    for (auto [sel, val] : instr.others().deref().as<HWValue>().pairwise()) {
      reprsPtrs.emplace_back(&reprs.emplace_back(bitAlias.getReprAliases(val)));
    }

    auto bits = *instr.other(1)->as<HWValue>().getNumBits();

    SmallVec<HWValue, 8> outFrags;
    HWInstrBuilder build{ctx, instr};

    auto seams = regValueFindCommonSeams(reprsPtrs);
    assert(seams.size() >= 2);
    if (seams.size() == 2)
      return false;

    auto handle = [&](uint32_t addr, uint32_t len) {
      SmallVec<std::pair<HWValue, HWValue>, 16> vals;
      vals.reserve(reprs.size());
      for (auto [i, repr] : Range{reprs}.enumerate()) {
        vals.emplace_back(instr.other(2 * i)->as<HWValue>(),
                          repr.get(build, addr, len, false));
      }
      auto fragV = build.buildOneHotMux(vals);
      outFrags.emplace_back(fragV);
    };

    uint32_t last = 0;
    for (auto seam : Range{seams}.drop_front()) {
      auto len = seam - last;
      assert(len != 0);
      handle(last, len);
      last = seam;
    }
    if (auto len = bits - last)
      handle(last, len);

    std::reverse(outFrags.begin(), outFrags.end());
    auto out = build.buildConcat(outFrags);
    replaceUses(instr.def(0)->as<WireRef>(), out);
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool sinkMUX(InstrRef instr) {
    if (config.liftMUX)
      return false;
    assert(instr.isOpc(HW_CONCAT));

    SmallVec<std::pair<uint32_t, uint32_t>, 4> ranges;
    size_t lastI = 0;
    HWValue lastSel;
    bool active = false;

    auto commit = [&](size_t i) {
      if (!active || i == lastI)
        return;
      active = false;
      if (i - lastI >= 2)
        ranges.emplace_back(lastI, i - lastI);
      lastI = i;
    };

    constexpr bool allowEmptyRegions = true;

    for (auto [i, op] : Range{instr.others()}.enumerate()) {
      if (auto wire = op->dyn_as<WireRef>();
          wire && wire.getDefI().isOpc(HW_MUX) &&
          wire.getDefI().def(0)->as<WireRef>().hasSingleUse()) {
        auto mux = wire.getDefI();
        auto sel = mux.other(0)->as<HWValue>();
        if (sel != lastSel)
          commit(i);
        if (!active) {
          lastI = i;
          lastSel = sel;
        }
        active = true;
      } else
        commit(i);
    }
    commit(instr.getNumOthers());

    if (ranges.empty() || (!allowEmptyRegions && ranges.size() != 1))
      return false;

    HWInstrBuilder build{ctx, instr};

    SmallVec<HWValue, 8> vals;
    uint32_t lastEnd = 0;
    for (auto range : ranges) {
      if (range.first != lastEnd) {
        vals.push_back_range(Range{instr.other_begin() + lastEnd,
                                   instr.other_begin() + range.first}
                                 .deref()
                                 .as<HWValue>());
      }

      auto ops = Range{instr.other_begin() + range.first,
                       instr.other_begin() + range.first + range.second};

      SmallVec<HWValue, 4> trueVals;
      SmallVec<HWValue, 4> falseVals;
      for (auto op : ops) {
        auto mux = op->as<WireRef>().getDefI();
        assert(mux.isOpc(HW_MUX));
        trueVals.emplace_back(mux.other(1)->as<HWValue>());
        falseVals.emplace_back(mux.other(2)->as<HWValue>());
      }
      auto sel =
          (*ops.begin())->as<WireRef>().getDefI().other(0)->as<HWValue>();
      vals.emplace_back(build.buildMux(sel, build.buildConcat(trueVals),
                                       build.buildConcat(falseVals)));
      lastEnd = range.first + range.second;
    }
    if (instr.getNumOthers() != lastEnd) {
      vals.push_back_range(Range{instr.other_begin() + lastEnd,
                                 instr.other_begin() + instr.getNumOthers()}
                               .deref()
                               .as<HWValue>());
    }

    auto val = build.buildConcat(vals);
    replaceUses(instr.def(0)->as<WireRef>(), val);
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool sinkOneHotMUX(InstrRef instr) {
    if (config.liftMUX)
      return false;
    assert(instr.isOpc(HW_CONCAT));

    SmallVec<std::pair<uint32_t, uint32_t>, 4> ranges;
    size_t lastI = 0;
    Range<step_iterator<dyno::InstrRef::iterator>> lastSel;

    bool active = false;

    auto commit = [&](size_t i) {
      if (!active || i == lastI)
        return;
      active = false;
      if (i - lastI >= 2)
        ranges.emplace_back(lastI, i - lastI);
      lastI = i;
    };

    constexpr bool allowEmptyRegions = true;

    for (auto [i, op] : Range{instr.others()}.enumerate()) {
      if (auto wire = op->dyn_as<WireRef>();
          wire && wire.getDefI().isOpc(HW_ONEHOT_MUX) &&
          wire.getDefI().def(0)->as<WireRef>().hasSingleUse()) {
        auto mux = wire.getDefI();
        auto sel = mux.others().step(2);
        if (active &&
            !sel.as<FatDynObjRef<>>().equals(lastSel.as<FatDynObjRef<>>()))
          commit(i);
        if (!active) {
          lastI = i;
          lastSel = sel;
        }
        active = true;
      } else
        commit(i);
    }
    commit(instr.getNumOthers());

    if (ranges.empty() || (!allowEmptyRegions && ranges.size() != 1))
      return false;

    HWInstrBuilder build{ctx, instr};

    OtherVec<HWValue> vals{ctx};
    uint32_t lastEnd = 0;
    for (auto range : ranges) {
      if (range.first != lastEnd) {
        vals.push_back_range(Range{instr.other_begin() + lastEnd,
                                   instr.other_begin() + range.first}
                                 .as<HWValue>());
      }

      auto ops = Range{instr.other_begin() + range.first,
                       instr.other_begin() + range.first + range.second};
      auto headMux = instr.other(range.first)->as<WireRef>().getDefI();

      OtherVec<HWValue> muxOperands{ctx, 1, headMux.getNumOthers()};

      for (unsigned i = 0; i < headMux.getNumOthers() / 2; i++) {
        OtherVec<HWValue> concatOperands{ctx, 1, range.second};
        for (auto op : ops) {
          auto subMux = op->as<WireRef>().getDefI();
          concatOperands.emplace_back(subMux.other(2 * i + 1)->as<HWValue>());
        }
        // select signal
        muxOperands.emplace_back(headMux.other(2 * i)->as<HWValue>());
        muxOperands.emplace_back(build.buildConcat(std::move(concatOperands)));
      }

      vals.emplace_back(build.buildOneHotMux(std::move(muxOperands)));
      lastEnd = range.first + range.second;
    }
    if (instr.getNumOthers() != lastEnd) {
      vals.push_back_range(Range{instr.other_begin() + lastEnd,
                                 instr.other_begin() + instr.getNumOthers()}
                               .deref()
                               .as<HWValue>());
    }

    auto val = build.buildConcat(std::move(vals));
    replaceUses(instr.def(0)->as<WireRef>(), val);
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool fuseInserts(InsertIRef insert) {
    auto outWire = insert.out()->as<WireRef>();
    while (outWire.getNumUses() == 1 &&
           outWire.getSingleUse()->instr().isOpc(HW_INSERT)) {
      auto other = outWire.getSingleUse()->instr().as<InsertIRef>();

      auto insGEP = insert.addr().dyn_as<PointerRef>();
      auto othGEP = other.addr().dyn_as<PointerRef>();
      if (!!insGEP != !!othGEP ||
          (insGEP &&
           !addressingFragsEqual(insGEP.getDef().instr().as<GEPIRef>(),
                                 othGEP.getDef().instr().as<GEPIRef>())))
        return false;

      auto thisBase = insert.getBase();
      auto thisLen = insert.getLen();

      auto otherBase = other.getBase();
      auto otherLen = other.getLen();

      // no intersect or touching -> continue walking the chain
      if (std::max(thisBase, otherBase) >
          std::min(thisBase + thisLen, otherBase + otherLen)) {
        outWire = other.out().as<WireRef>();
        continue;
      }

      auto low = std::min(thisBase, otherBase);
      auto high = std::max(thisBase + thisLen, otherBase + otherLen);
      auto len = high - low;

      HWInstrBuilder build{ctx, other};

      // use RegisterValue for easy merging
      RegisterValue val{nullref, len, 0, false, nullopt};
      val.overwrite(insert.val()->as<HWValue>(), 0, thisBase - low, thisLen);
      val.overwrite(other.val()->as<HWValue>(), 0, otherBase - low, otherLen);

      auto outWire = build.buildInsert(
          other.in()->as<HWValue>(), val.get(build, false), low, other.terms());
      replaceUses(other.out()->as<WireRef>(), outWire);
      // skip inserting, fused version handles instead
      replaceUses(insert.out()->as<WireRef>(), insert.in()->as<HWValue>());
      deleteMatchedInstr(other);
      deleteMatchedInstr(insert);
      return PAT_TRUE;
    }
    return false;
  }

  PatBool simplifyDeMorgan(InstrRef instr) {
    if (!config.simplifyDeMorgan)
      return false;
    unsigned inverted = 0;
    for (auto op : instr.others()) {
      if (op->is<WireRef>() && op->as<WireRef>().getDefI().isOpc(OP_NOT))
        inverted++;
    }
    // todo: check output inverted free?, operand inversions free?
    if (inverted <= round_up_div(instr.getNumOthers(), 2u))
      return false;

    // if (instr.getNumOthers() & 1) {
    //   if (inverted <= instr.getNumOthers() / 2U)
    //     return false;
    // } else if (!(instr.getNumOthers() & 1)) {
    //   if (instr.isOpc(OP_AND) ? (inverted <= instr.getNumOthers() / 2U)
    //                           : (inverted < instr.getNumOthers() / 2U))
    //     return false;
    // }

    HWInstrBuilder build{ctx, instr};
    SmallVec<HWValue, 8> ops;
    ops.reserve(instr.getNumOthers());
    for (auto op : instr.others())
      ops.emplace_back(build.buildNot(op->as<HWValue>()));

    HWValue val;
    if (instr.isOpc(OP_OR))
      val = build.buildAnd(ops);
    else
      val = build.buildOr(ops);

    replaceUses(instr.def(0)->as<WireRef>(), build.buildNot(val));
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool simplifyBitAliases(InstrRef instr) {
    // Main function for canoncializing addressing. This gets quite ugly, we
    // have to match instrs to see if the existing canonical pattern exists
    // already (return false if it does) and else build it. Currently doing all
    // the compares manually. Maybe implement this w/ DSL or continuous CSE (
    // build abstract instructions and check if equal to actual) in the future.
    auto defW = instr.def(0)->as<WireRef>();
    auto aliases = bitAlias.getReprAliases(defW);
    assert(aliases.frags.size() != 0);
    HWInstrBuilder build{ctx, instr};

    auto operandEqualsFrag = [&](HWValue val,
                                 RegisterValueFragment &frag) -> HWValue {
      auto instr = !val.is<WireRef>() ? nullref : val.as<WireRef>().getDefI();
      auto fragRef = ctx.resolve(frag.ref);
      if (frag.srcAddr == 0 && frag.ref == val && frag.len == val.getNumBits())
        return nullref;
      if (frag.srcAddr == 0) {
        if (instr && instr.isOpc(OP_TRUNC) &&
            instr.other(0)->as<HWValue>() == frag.ref &&
            instr.def(0)->as<HWValue>().getNumBits() == frag.len)
          return nullref;
        return build.buildTrunc(frag.len, fragRef);
      } else {
        if (instr && instr.isOpc(HW_SPLICE) &&
            instr.as<SpliceIRef>().isConstantOffs() &&
            instr.as<SpliceIRef>().getBase() == frag.srcAddr &&
            instr.as<SpliceIRef>().getLen() == frag.len &&
            instr.as<SpliceIRef>().in()->thin() == frag.ref)
          return nullref;
        return build.buildSplice(fragRef, frag.len, frag.srcAddr);
      }
    };

    if (aliases.frags.size() == 1) {
      auto &frag = aliases.frags.front();
      auto repl = operandEqualsFrag(defW, frag);
      if (!repl)
        return false;
      // keep old wire to avoid sorting all uses
      // todo: do this properly with builder def arg
      if (repl.is<WireRef>() && repl.as<WireRef>().getNumUses() == 0) {
        instr.def(0).replace(FatDynObjRef{nullref});
        repl.as<WireRef>().getSingleDef()->replace(defW);
        // knownBits.recomputeAt(defW);
        // bitAlias.recomputeAt(defW);
        ctx.getStore<Wire>().destroy(repl.as<WireRef>());
      } else {
        replaceUses(defW, repl);
      }
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    auto matchInsert = [&]() -> Optional<int> {
      auto &front = aliases.frags[0];
      auto &mid = aliases.frags[1];
      auto &end = aliases.frags[2];
      if (front.ref != end.ref || front.srcAddr != 0 ||
          end.srcAddr != end.dstAddr)
        return nullopt;
      auto pad = ctx.resolve(front.ref).as<HWValue>();
      if (pad.getNumBits() != aliases.getLen())
        return nullopt;
      auto midRef = ctx.resolve(mid.ref).as<HWValue>();
      HWValue midVal;

      if (instr.isOpc(HW_INSERT)) {
        auto insert = instr.as<InsertIRef>();
        if (insert.isConstantOffs() && insert.in()->thin() == front.ref &&
            insert.getLen() == mid.len && insert.getBase() == mid.dstAddr &&
            insert.getMemoryLen() == (front.len + mid.len + end.len)) {
          if (insert.val()->thin() == mid.ref)
            return false;
          midVal = operandEqualsFrag(insert.val()->as<HWValue>(), mid);
          if (!midVal)
            return false;
        } else
          midVal = build.buildSplice(midRef, mid.len, mid.srcAddr);
      } else
        midVal = build.buildSplice(midRef, mid.len, mid.srcAddr);

      auto out = build.buildInsert(pad, midVal, mid.dstAddr);
      replaceUses(defW, out);
      deleteMatchedInstr(instr);
      return true;
    };
    if (aliases.frags.size() == 3)
      if (auto rv = matchInsert())
        return PAT_BOOL(*rv);

    SmallVec<HWValue, 16> operands;
    bool anyMismatch = false;

    InstrRef concat =
        (instr.isOpc(HW_CONCAT) && instr.getNumOthers() == aliases.frags.size())
            ? instr
            : nullref;
    for (unsigned i = 0; i < aliases.frags.size(); i++) {
      auto &frag = aliases.frags[aliases.frags.size() - i - 1];
      auto existing = concat ? concat.other(i)->as<HWValue>() : nullref;
      auto op = operandEqualsFrag(existing, frag);
      if (!op) {
        assert(existing);
        operands.emplace_back(existing);
      } else {
        operands.emplace_back(op);
        anyMismatch = true;
      }
    }

    if (!anyMismatch)
      return false;

    auto ib = build.buildInstrRaw(HW_CONCAT, 1 + aliases.frags.size());
    build.setInsertPoint(ib.instr());
    ib.addRef(instr.def(0)->as<WireRef>()).other();
    instr.def(0).replace(FatDynObjRef{nullref});
    ib.addRefs(operands);
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool coalesceConcatOfLoads(InstrRef concat) {
    struct OutLoad {
      ObjRef<Register> reg;
      uint32_t addr;
      uint32_t len;
    };
    SmallVec<std::variant<OutLoad, HWValue>, 8> outOps;

    RegisterRef current = nullref;
    uint32_t currentDst = 0;
    uint32_t currentSrc = 0;

    uint32_t bits = 0;

    HWInstrBuilder build{ctx, concat};
    auto flush = [&]() {
      if (!current)
        return;
      outOps.emplace_back(OutLoad(current, currentSrc, bits - currentDst));
      current = nullref;
    };

    for (auto op : Range{concat.others()}.reverse()) {
      if (op->is<ConstantRef>()) {
        flush();
        outOps.emplace_back(op->as<ConstantRef>());
        bits += op->as<ConstantRef>().getNumBits();
        continue;
      }
      auto wire = op->as<WireRef>();
      auto instr = wire.getDefI();

      // look through splices
      auto spliceBase = 0;
      auto spliceLen = wire.getNumBits();
      if (auto splice = instr.dyn_as<SpliceIRef>();
          splice && splice.isConstantOffs() && splice.in()->is<WireRef>()) {
        spliceBase = splice.getBase();
        spliceLen = splice.getLen();
        instr = splice.in()->as<WireRef>().getDefI();
      }

      if (!instr.isOpc(HW_LOAD) || !instr.as<LoadIRef>().isConstantOffs()) {
        flush();
        bits += *wire.getNumBits();
        outOps.emplace_back(wire);
        continue;
      }
      auto load = instr.as<LoadIRef>();

      auto base = load.getBase() + spliceBase;

      if (current &&
          (current != load.reg() || base != currentSrc + (bits - currentDst))) {
        flush();
      }

      if (!current) {
        current = load.reg();
        currentSrc = base;
        currentDst = bits;
      } else {
        ;
      }

      bits += *wire.getNumBits();
    }
    flush();

    if (outOps.size() >= concat.getNumOthers())
      return false;

    OperandVec<HWValue> concatOut{ctx, 1, outOps.size()};
    concatOut.emplace_back(concat.def()->as<WireRef>());
    concat.def().replace(FatDynObjRef<>{nullref});

    for (auto &op : outOps) {
      if (auto outLoad = std::get_if<OutLoad>(&op)) {
        concatOut.emplace_back(build.buildLoad(ctx.resolve(outLoad->reg),
                                               outLoad->len, outLoad->addr));
      } else if (auto hwVal = std::get_if<HWValue>(&op)) {
        concatOut.emplace_back(*hwVal);
      } else
        unreachable();
    }

    concatOut.others().do_reverse();
    if (concatOut.getNumOthers() == 1)
      replaceUses(concatOut[0].as<WireRef>(), concatOut[1]);
    else
      build.buildConcat(std::move(concatOut));
    deleteMatchedInstr(concat);
    return PAT_TRUE;
  }

  PatBool reduceBitWidthICMP(InstrRef instr) {
    uint32_t minLeading = UINT32_MAX;

    WireRef outWire = instr.def(0)->as<WireRef>();
    uint32_t bits = *instr.other(0)->as<HWValue>().getNumBits();

    SmallVec<BigInt, 2> inputKnownBits;

    auto combineLeading = [&](BigInt &known) {
      auto newLeading = BigInt::leadingNonUnk(known);
      if (newLeading <= 1)
        return false;
      minLeading = std::min(minLeading, newLeading);
      return true;
    };

    for (auto op : instr.others()) {
      auto known = knownBits.getKnownBits(op->as<HWValue>());
      if (!combineLeading(known))
        return false;
      inputKnownBits.emplace_back(known);
    }

    if (minLeading == 0)
      return false;

    uint32_t activeBits = bits - minLeading;
    assert(activeBits > 0 && "constprop should have handled this");
    if (activeBits == bits)
      return false;
    assert(activeBits < bits);

    for (auto &bigInt : inputKnownBits) {
      BigInt::rangeSelectOp4S(bigInt, bigInt, activeBits,
                              bigInt.getNumBits() - activeBits);
    }
    bool equal = true;
    for (auto &bigInt : Range{inputKnownBits}.drop_front()) {
      if (bigInt != inputKnownBits.front()) {
        equal = false;
        break;
      }
    }
    if (!equal) {
      if (instr.isOpc(OP_ICMP_EQ, OP_ICMP_NE)) {
        replaceUses(outWire, ConstantRef::fromBool(instr.isOpc(OP_ICMP_NE)));
        return PAT_TRUE;
      }
      BigInt::ICmpPred pred =
          BigInt::ICmpPred(instr.getOpcode().num - OP_ICMP_EQ.opc.num);
      assert(pred >= BigInt::ICmpPred::ICMP_EQ &&
             pred <= BigInt::ICmpPred::ICMP_SGE);
      replaceUses(outWire, ConstantRef::fromBool(BigInt::icmpOp(
                               inputKnownBits[0], inputKnownBits[1], pred)));
      return PAT_TRUE;
    }

    HWInstrBuilder build{ctx};

    build.setInsertPoint(instr);
    auto ibAdd =
        build.buildInstrRaw(instr.getDialectOpcode(), instr.getNumOperands());
    ibAdd.addRef(outWire).other();
    build.setInsertPoint(ibAdd.instr());
    for (auto op : instr.others()) {
      auto truncd = build.buildTrunc(activeBits, op->as<HWValue>());
      ibAdd.addRef(truncd);
    }
    build.setInsertPoint(instr);

    // instr.def(0).replace(FatDynObjRef<>{nullref});
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  PatBool simplifyAndCanonicalizeCommOps(InstrRef root) {
    SmallVec<WireRef, 8> operands;
    SmallVec<ConstantRef, 8> constants;
    SmallVec<InstrRef, 4> stack{root};
    auto opc = root.getDialectOpcode();

    auto oldDefW = root.def(0)->as<WireRef>();

    bool change = false;
    while (!stack.empty()) {
      auto instr = stack.pop_back_val();
      // std::optional<DialectOpcode> extendType = std::nullopt;
      // uint32_t extendBits;
      // auto defWire = instr.def(0)->as<WireRef>();

      // if (oldDefW.getNumBits() != defWire.getNumBits()) {
      //   assert(*oldDefW.getNumBits() > *defWire.getNumBits());
      //   auto extendInstr = defWire.getSingleUse()->instr();
      //   auto extendWire = extendInstr.def(0)->as<WireRef>();
      //   extendBits = *extendWire.getNumBits();
      //   auto thisBits = *defWire.getNumBits();
      //   if (extendBits > thisBits)
      //     extendType = extendInstr.getDialectOpcode();
      // }
      // auto expandIfNecessary = [&](HWValue value) {
      //   if (!extendType)
      //     return value;
      //   return HWInstrBuilder{ctx,
      //   ctx.getCtx<CoreDialectContext>().cfg[root]}.buildExt(
      //       extendBits, value, *extendType);
      // };

      for (auto operand : instr.others()) {
        if (auto asWire = operand->dyn_as<WireRef>()) {
          auto defI = asWire.getSingleDef()->instr();

          // // eagerly fuse other ops even if done on fewer bits. expectation
          // // is that optimizer can nicely handle extends on operands.
          // if (defI.isOpc(OP_ZEXT, OP_SEXT, OP_ANYEXT) &&
          //     asWire.hasSingleUse()) {
          //   asWire = defI.other(0)->as<WireRef>();
          //   defI = asWire.getDefI();
          // }
          if (defI.isOpc(opc) && asWire.hasSingleUse() &&
              config.fuseCommutative) {
            stack.emplace_back(defI);
            deleteMatchedInstr(defI);
            change = true;
            continue;
          }

          operands.emplace_back(operand->as<WireRef>());
          continue;
        }
        if (operand != *instr.end() - 1)
          change = true;
        constants.emplace_back(operand->as<ConstantRef>());
        continue;
      }
    }

    change |= constants.size() > 1;

    if (constants.size() > 1) {
      cbuild.val(constants.front());
      switch (*root.getDialectOpcode()) {
#define FUNC(opc, hb, cb, bib)                                                 \
  case *opc:                                                                   \
    for (auto val : Range{constants}.drop_front())                             \
      cbuild.cb(val);                                                          \
    break;
        FOR_HW_COMM_OPS(FUNC)
#undef FUNC
      }
      constants.front() = cbuild.get();
    }
    if (!constants.empty()) {
      switch (*root.getDialectOpcode()) {
      case *OP_OR:
        if (constants[0].valueEqualsS(-1)) {
          deleteMatchedInstr(root);
          replaceUses(oldDefW, cbuild.ones(*oldDefW->numBits).get());
          return PAT_TRUE;
        }
        [[fallthrough]];
      case *OP_XOR:
      case *OP_ADD:
        if (constants[0].valueEquals(0)) {
          change |= 1;
          constants.clear();
        }
        break;
      case *OP_AND:
        if (constants[0].valueEquals(0)) {
          deleteMatchedInstr(root);
          replaceUses(oldDefW, cbuild.zero(*oldDefW->numBits).get());
          return PAT_TRUE;
        }
        if (constants[0].valueEqualsS(-1)) {
          change |= 1;
          constants.clear();
        }
        break;
      default:;
      }
    }

    if (operands.size() + constants.size() <= 1) {
      if (operands.size() + constants.size() == 0) {
        switch (*root.getDialectOpcode()) {
        case *OP_XOR:
        case *OP_ADD:
        case *OP_OR: {
          deleteMatchedInstr(root);
          replaceUses(oldDefW, cbuild.zero(*oldDefW->numBits).get());
          return PAT_TRUE;
        }
        case *OP_MUL: {
          deleteMatchedInstr(root);
          replaceUses(oldDefW, cbuild.one(*oldDefW->numBits).get());
          return PAT_TRUE;
        }
        case *OP_AND: {
          deleteMatchedInstr(root);
          replaceUses(oldDefW, cbuild.ones(*oldDefW->numBits).get());
          return PAT_TRUE;
        }
        default:
          break;
        }
        dyno_unreachable("no neutral element");
      }
      switch (*root.getDialectOpcode()) {
      case *OP_ADD:
      case *OP_AND:
      case *OP_OR:
      case *OP_XOR:
      case *OP_MUL:
        deleteMatchedInstr(root);
        if (constants.size() == 1)
          replaceUses(oldDefW, constants[0]);
        else
          replaceUses(oldDefW, operands[0]);
        return PAT_TRUE;
      }
      dyno_unreachable("no 1-ary output value");
    }

    if (!std::is_sorted(operands.begin(), operands.end(),
                        HWInstrBuilder::commutativeOpWireOrder))
      change = true;

    if (!change) {
      return false;
    }
    deleteMatchedInstr(root);
    HWInstrBuilder build{ctx};
    build.setInsertPoint(ctx.getCtx<CoreDialectContext>().cfg[root]);

    std::sort(operands.begin(), operands.end(),
              HWInstrBuilder::commutativeOpWireOrder);

    ++build.insert;
    auto ibuild = build.buildInstrRaw(opc, 1 + operands.size() +
                                               (constants.empty() ? 0 : 1));

    // todo: steal slot mechanism
    ibuild.addRef(oldDefW);
    root.def(0).replace(FatDynObjRef{nullref});

    ibuild.other();
    for (auto operand : operands)
      ibuild.addRef(operand);
    if (!constants.empty())
      ibuild.addRef(constants[0]);

    return PAT_TRUE;
  }

  PatBool nonTemporalLoadElim(LoadIRef load) {
    auto proc = load.parentProc(ctx);
    if (!proc.isOpc(HW_NETLIST_PROCESS_DEF))
      return false;
    auto storeI = load.reg().iref().getSingleStore();
    if (!storeI)
      return false;
    auto store = StoreIRef{storeI};
    if (!store.isFullReg())
      return false;
    if (store.parentProc(ctx) != proc)
      return false;
    HWInstrBuilder build{ctx, load};

    auto val = build.buildSplice(store.value(), load.getLen(), load.getBase(),
                                 load.terms());
    if (load.value() != val) {
      replaceUses(load.value(), val);
      deleteMatchedInstr(load);
    } else {
      deleteMatchedInstr(store);
    }

    return PAT_TRUE;
  }

  PatBool storeValConstProp(StoreIRef instr) {
    if (!instr.isFullReg())
      return false;
    HWValueOrReg ref = nullref;
    bool inverse = false;
    if (auto asConst = instr.value().dyn_as<ConstantRef>())
      ref = asConst;
    else if (auto asWire = instr.value().dyn_as<WireRef>()) {
      if (instr.isOpc(HW_STORE_DEFER))
        return false;

      if (asWire.getDefI().isOpc(OP_NOT)) {
        inverse = true;
        HWValue op = asWire.getDefI().other(0)->as<HWValue>();
        if (!op.is<WireRef>())
          return false;
        asWire = op.as<WireRef>();
      }

      if (!asWire.getDefI().isOpc(HW_LOAD))
        return false;

      auto load = asWire.getDefI().as<LoadIRef>();
      if (!load.isFullReg())
        return false;
      if (load.reg().getNumBits())
        ref = load.reg();
    }

    RegisterRef reg = instr.reg();
    SmallVec<OperandRef, 4> uses;
    for (auto use : reg.uses()) {
      if (use.instr().isOpc(HW_STORE, HW_STORE_DEFER)) {
        if (use.instr() != instr) {
          return false;
        }
        continue;
      }
      // can't do const prop on instances
      if (ref.is<ConstantRef>() &&
          use.instr().isOpc(HW_INSTANCE, HW_TRIGGER_DEF, HW_FLIP_FLOP,
                            HW_LATCH)) {
        return false;
      }
      // can only do inversion on storage elements
      if (inverse && use.instr().isOpc(HW_INSTANCE))
        return false;
      uses.emplace_back(use);
    }

    // If the reg we're storing to is a port of some kind try replacing the
    // other way around.
    if (!reg.iref().isOpc(HW_REGISTER_DEF)) {
      if (!ref.is<RegisterRef>())
        return false;
      if (!ref.as<RegisterRef>().iref().isOpc(HW_REGISTER_DEF))
        return false; // nothing to be done if both are ports.
      if (inverse)
        return false;
      replaceUses(ref.as<RegisterRef>(), reg);
      deleteMatchedInstr(instr);
      deleteMatchedInstr(ref.as<RegisterRef>().iref());
      return PAT_TRUE;
    }

    auto inverseUse = [&](OperandRef use) {
      auto instr = use.instr();
      HWInstrBuilder build{ctx, instr};
      build.insert = build.insert.succ();
      switch (*instr.getDialectOpcode()) {
      case *HW_LOAD: {
        auto defW = instr.def(0)->as<WireRef>();
        auto invW = ctx.getStore<Wire>().create(*defW.getNumBits());
        replaceUses(defW, invW);
        build.buildInstrRaw(OP_NOT, 2).addRef(invW).other().addRef(defW);
        break;
      }

      case *HW_TRIGGER_DEF: {
        auto asTrigger = instr.as<TriggerIRef>();
        unsigned idx = use - *instr.other_begin();
        asTrigger.oref()->inverseMode(idx);
        break;
      }

      default:
        dyno_unreachable("register use polarity can't be inverted");
      }
    };

    if (auto asRegRef = ref.dyn_as<RegisterRef>()) {
      if (asRegRef == reg) {
        if (inverse)
          return false;
        deleteMatchedInstr(instr);
        return PAT_TRUE;
      }
      auto &regNameInfo = ctx.getCtx<HWDialectContext>().regNameInfo;
      regNameInfo.copyNames(reg, asRegRef);
      for (auto use : uses) {
        use.replace(asRegRef);
        if (inverse)
          inverseUse(use);
        cseMap.erase(use.instr());
        currentReplaced.emplace_back(use);
      }
    } else if (auto asConstRef = ref.dyn_as<ConstantRef>()) {
      assert(!inverse);
      HWInstrBuilder build{ctx};
      for (auto use : uses) {
        auto asLoad = use.instr().as<LoadIRef>();
        build.setInsertPoint(asLoad);
        auto splice = build.buildSplice(asConstRef, asLoad.getLen(),
                                        asLoad.getBase(), asLoad.terms());
        replaceUses(asLoad.value(), splice);
        deleteMatchedInstr(use.instr());
      }
    } else
      unreachable();

    deleteMatchedInstr(reg.iref());
    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  template <typename Ref> PatBool simplifyYieldValues(Ref instr) {
    if (!config.simplifyYieldValues)
      return false;
    if (instr.getNumYieldValues() == 0)
      return false;
    SmallVec<HWValue, 32> yieldValues;
    yieldValues.reserve(instr.getNumYieldValues() * instr.getNumCases());

    DynSymbSet<SmallVec<uint64_t, 1>, 1, ~0UL> equal(instr.getNumYieldValues());
    for (auto [front, yield] : instr.caseYields().mark_front()) {
      assert(yield);
      for (auto op : yield)
        yieldValues.emplace_back(op->template as<HWValue>());
      if (front)
        continue;
      for (auto [i, op] : Range{yield}.enumerate()) {
        if (op->template as<HWValue>() != yieldValues[i])
          equal[i] = 0;
      }
    }

    auto unused = [&](unsigned i) {
      assert(i < instr.getNumYieldValues());
      return instr.yieldValues()
                 .begin()[i]
                 ->template as<WireRef>()
                 .getNumUses() == 0;
    };

    auto cnt = Range{equal}.enumerate().count_if(
        [&](auto pair) { return pair.second || unused(pair.first); });

    // return if nothing changed
    if (cnt == 0)
      return false;

    auto rem = instr.getNumYieldValues() - cnt;

    HWInstrBuilder build{ctx};

    // re-build yield instrs
    for (auto yield : instr.caseYields()) {
      if (rem != 0) {
        build.setInsertPoint(HWInstrRef{yield}.parentBlock(ctx).end());
        auto ib = build.buildInstrRaw(yield.getDialectOpcode(), rem);
        ib.other();
        for (auto [i, op] : Range{yield}.enumerate()) {
          if (equal[i] || unused(i))
            continue;
          ib.addRef(op->template as<HWValue>());
        }
      }
      deleteMatchedInstr(yield);
    }

    // re-build parent instr
    build.setInsertPoint(instr);
    auto ib = build.buildInstrRaw(instr.getDialectOpcode(),
                                  instr.getNumOperands() - cnt);
    for (auto def : instr.defs()) {
      int idx = def - instr.getYieldValue(0);
      auto ref = def->fat();
      if (idx >= 0 && (unsigned)idx < instr.getNumYieldValues()) {
        if (unused(idx)) {
          // replace with nullref already, we don't want this double defined
          // in case replaceUses is called.
          def.replace(FatDynObjRef{nullref});
          continue;
        }
        if (equal[idx]) {
          def.replace(FatDynObjRef{nullref});
          replaceUses(ref.template as<WireRef>(), yieldValues[idx]);
          continue;
        }
      }
      def.replace(FatDynObjRef{nullref});
      ib.addRef(ref);
    }
    ib.other();
    ib.addRefs(instr.others().transform(
        [](size_t, OperandRef ref) { return ref->fat(); }));

    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  // todo: rewrite GEP specific (replace uses of ptr if constant)
  PatBool simplifyAddressing(GEPIRef instr) {
    HWInstrBuilder build{ctx, instr};

    bool change = false;
    bool oob = false;

    uint32_t baseOffs = instr.getBase();
    SmallVec<AddressGenTerm, 4> terms;
    for (auto term : instr.terms()) {
      if (auto asConst = term.getIdx().template dyn_as<ConstantRef>();
          asConst && !asConst.getIs4S()) {
        baseOffs += asConst.getExactVal() * term.getFact();
        if (term.getMax())
          oob |= asConst.getExactVal() >= *term.getMax();
        change = true;
        continue;
      }

      if (term.getMax() == 1) {
        // drop single-element dimension
        change = true;
        continue;
      }

      auto asWire = term.getIdx().template as<WireRef>();
      if (asWire.getDefI().isOpc(OP_MUL) &&
          asWire.getDefI().getNumOthers() == 2 &&
          asWire.getDefI().other(1)->template is<ConstantRef>()) {
        auto mul = asWire.getDefI();
        auto constant = mul.other(1)->template as<ConstantRef>();
        auto max = term.getMax();
        if (max)
          *max = round_up_div(*max, constant.getExactVal());
        terms.emplace_back(mul.other(0)->template as<HWValue>(),
                           term.getFact() * constant.getExactVal(), max);
        change = true;
        continue;
      }

      auto known = knownBits.getKnownBits(asWire);
      assert(known.getNumBits() == 32);
      if (auto numKnown = BigInt::trailingNonUnk(known);
          numKnown > 0 && numKnown != 32) {
        BigInt::resizeOp4S(known, known, numKnown);
        assert(!known.getIs4S());

        baseOffs += known.getExactVal() * term.getFact();

        auto newIdx = build.buildZExt(
            32, build.buildSplice(asWire, *asWire.getNumBits() - numKnown,
                                  numKnown));
        auto fact = 1u << numKnown;
        auto max = term.getMax();
        if (max)
          *max = round_up_div(*max, fact);
        terms.emplace_back(newIdx, term.getFact() * fact, max);
        change = true;
        continue;
      }

      terms.emplace_back(term);
    }

    (void)oob;
    // todo: uncomment. need to handle poison semantics everywhere or prioritize
    // in instcombine?
    // if (oob) {
    //   replaceUses(instr.def()->as<PointerRef>(), ConstantRef::undef32());
    //   deleteMatchedInstr(instr);
    //   return PAT_TRUE;
    // }

    if (terms.empty()) {
      replaceUses(instr.def()->as<PointerRef>(),
                  ConstantRef::fromU32(baseOffs));
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    if (!change)
      return false;

    unsigned termDiff = instr.getNumTerms() - terms.size();
    unsigned numOperands = instr.getNumOperands() - termDiff * 3;

    auto ib = build.buildInstrRaw(instr.getDialectOpcode(), numOperands);

    for (auto def : instr.defs()) {
      ib.addRef(def->fat());
      def.replace(FatDynObjRef{nullref});
    }
    ib.other();
    for (auto use : Range{instr.other_begin(),
                          instr.other_begin() + instr.addressGenBaseIndex()}) {
      ib.addRef(use->fat());
    }
    ib.addRef(ConstantRef::fromU32(baseOffs));
    for (auto term : terms)
      ib.addRef(term.getIdx())
          .addRef(ConstantRef::fromU32(term.getFact()))
          .addRef(ConstantRef::fromU32(term.getMax().value_or(~0)));

    deleteMatchedInstr(instr);
    return PAT_TRUE;
  }

  void replaceMultiwayWithBlock(auto instr, BlockRef block) {
    DeepCopier copier{ctx};
    copier.moveInstrs(
        block.begin(), ctx.getCFG()[instr],
        [&](DeepCopier *, InstrRef cInstr, BlockRef_iterator<true>) {
          if (cInstr == *block.end().pred() && cInstr.isOpc(OP_YIELD) &&
              // fixme: only need this for dead old yields, no longer required
              // with eager delete
              !instr.yieldValues().empty()) {
            for (auto [out, act] :
                 instr.yieldValues().template as<WireRef>().zip(
                     cInstr.others().as<HWValue>()))
              replaceUses(out, act);
            return true;
          }
          return false;
        });
  }

  PatBool simplifyIfStmt(IfInstrRef instr) {
    if (auto cCond = instr.getCondValue()->dyn_as<ConstantRef>();
        cCond && !cCond.getIs4S()) {
      auto activeBlock =
          cCond.valueEquals(1) ? instr.getTrueBlock() : instr.getFalseBlock();
      if (activeBlock) // if w/o else may not have false block
        replaceMultiwayWithBlock(instr, activeBlock);
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    if (!instr.yieldValues().empty() && instr.getTrueBlock().size() == 1 &&
        instr.getFalseBlock() && instr.getFalseBlock().size() == 1) {

      HWInstrBuilder build{ctx, instr};
      for (auto [outW, trueV, falseV] :
           instr.yieldValues()
               .as<WireRef>()
               .zip(instr.getInnerYieldTrue().others().as<HWValue>())
               .zip(instr.getInnerYieldFalse().others().as<HWValue>())
               .flat()) {
        auto val =
            build.buildMux(instr.getCondValue()->as<HWValue>(), trueV, falseV);
        replaceUses(outW, val);
      }
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    return PAT_FALSE;
  }

  PatBool simplifySwitchStmt(SwitchInstrRef instr) {
    if (instr.caseInstrs().empty()) {
      assert(instr.yieldValues().empty() && "malformed switch");
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    SmallDenseSet<DynObjRef, 64> labels;
    labels.reserve(instr.getNumCases());

    auto bits = *instr.cond()->as<HWValue>().getNumBits();
    using case_cnt_t = __uint128_t;
    std::optional<case_cnt_t> coveredCases =
        (bits < bit_mask_sz<case_cnt_t>) ? std::make_optional(0) : std::nullopt;

    bool allConst = true;
    bool change = false;

    Optional<DialectOpcode> caseOpc{};
    CaseInstrRef defaultCase = nullref;
    for (auto caseI : instr.caseInstrs()) {
      if (caseI.isDefault()) {
        defaultCase = caseI;
        continue;
      }

      caseOpc = caseOpc.value_or(caseI.getDialectOpcode());
      if (caseOpc != caseI.getDialectOpcode())
        return false; // not generated currently. todo

      SmallVec<HWValue, 8> uniqueLabels(reserve_tag, caseI.labels().size());
      for (auto label : caseI.labels().as<HWValue>()) {
        auto isConstMatch = [&]() {
          if (!allConst || !label.is<ConstantRef>() ||
              !instr.cond()->is<ConstantRef>())
            return false;
          auto opc = BigInt::ICMP_CEQ;
          if (caseI.isOpc(HW_CASE_Z))
            opc = BigInt::ICMP_CZEQ;
          if (caseI.isOpc(HW_CASE_X))
            opc = BigInt::ICMP_CXEQ;
          return bool(BigInt::icmpOp4S(label.as<ConstantRef>(),
                                       instr.cond()->as<ConstantRef>(), opc));
        };

        if (label == instr.cond()->as<HWValue>() || isConstMatch()) {
          replaceMultiwayWithBlock(instr, caseI.block());
          deleteMatchedInstr(instr);
          return PAT_TRUE;
        }

        auto [found, it] = labels.findOrInsert(label);
        if (!found)
          uniqueLabels.emplace_back(label);

        if (allConst &= label.is<ConstantRef>()) {
          if (coveredCases && caseI.isOpc(OP_CASE))
            (*coveredCases)++;
          auto addFreeBitCases = [&](FourState bval, auto... opc) {
            if (!caseI.isOpc(opc...) || !coveredCases)
              return;
            auto free = BigInt::countBits4SExact(label.as<ConstantRef>(), bval);
            auto sum = *coveredCases + (case_cnt_t(1) << free);
            if (free >= bit_mask_sz<case_cnt_t> || sum < coveredCases) {
              coveredCases.reset();
              return;
            }
            coveredCases = sum;
          };
          addFreeBitCases(FourState::SZ, HW_CASE_Z, HW_CASE_X);
          addFreeBitCases(FourState::SX, HW_CASE_X);
        } else
          coveredCases.reset();
      }

      if (uniqueLabels.empty()) {
        deleteMatchedInstr(caseI);
        change = true;
        continue;
      }

      if (uniqueLabels.size() == uint32_t(caseI.labels().size()))
        continue;

      HWInstrBuilder build{ctx, caseI};
      auto ib = build.buildInstrRaw(caseI.getDialectOpcode(),
                                    1 + uniqueLabels.size());
      ib.addRef(caseI.block()).other().addRefs(uniqueLabels);
      caseI.def(0).replace(FatDynObjRef<>{nullref});
      deleteMatchedInstr(caseI);
      change = true;
    }

    if (instr.cond().is<ConstantRef>() && allConst && defaultCase) {
      replaceMultiwayWithBlock(instr, defaultCase.block());
      deleteMatchedInstr(instr);
      return PAT_TRUE;
    }

    if (!defaultCase || !coveredCases || *coveredCases != case_cnt_t(1) << bits)
      return PAT_BOOL(change);

    deleteMatchedInstr(defaultCase);
    return PAT_TRUE;
  }

  PatBool manual(InstrRef instr) {
#define MATCH(x)                                                               \
  if (auto trueV = x)                                                          \
    return trueV;

    if (instr.getNumDefs() == 1 && instr.def(0)->is<WireRef>())
      MATCH(knownBitsConstProp(instr))

    if (instr.isOpc(HW_GEP))
      MATCH(simplifyAddressing(instr.as<GEPIRef>()))

    switch (*instr.getDialectOpcode()) {
#define LAMBDA(opc, ib, cb, bib) case *opc:
      FOR_HW_COMM_OPS(LAMBDA)
#undef LAMBDA
      MATCH(simplifyAndCanonicalizeCommOps(instr))
      break;

    case *HW_STORE:
    case *HW_STORE_DEFER: {
      MATCH(storeValConstProp(instr.as<StoreIRef>()))
      MATCH(inferLatch(instr.as<StoreIRef>()))
      break;
    }

    case *HW_LOAD: {
      MATCH(nonTemporalLoadElim(instr.as<LoadIRef>()))
      break;
    }

    case *HW_CONCAT:
    case *OP_TRUNC:
    case *HW_SPLICE:
    case *HW_INSERT: {
      MATCH(simplifyBitAliases(instr))
      break;
    }

    case *OP_YIELD: {
      auto parent = HWInstrRef{instr}.parentBlock(ctx).defI();
      if (parent.isOpc(OP_IF)) {
        MATCH(simplifyYieldValues(instr.as<IfInstrRef>()))
      } else if (parent.isOpc(OP_CASE, OP_CASE_DEFAULT, HW_CASE_Z, HW_CASE_X)) {
        auto swInstr =
            HWInstrRef{parent}.parentBlock(ctx).defI().as<SwitchInstrRef>();
        assert(swInstr.isOpc(OP_SWITCH));
        MATCH(simplifyYieldValues(swInstr))
      }
      break;
    }

    case *OP_IF: {
      MATCH(simplifyIfStmt(instr.as<IfInstrRef>()))
      MATCH(simplifyYieldValues(instr.as<IfInstrRef>()))
      break;
    }

    case *OP_SWITCH: {
      MATCH(simplifySwitchStmt(instr.as<SwitchInstrRef>()))
      MATCH(simplifyYieldValues(instr.as<SwitchInstrRef>()))
      break;
    }

    case *HW_MUX: {
      MATCH(liftMUX(instr))
      break;
    }

    case *HW_ONEHOT_MUX: {
      MATCH(mergeOneHotMux(instr))
      MATCH(optimizeOneHotMux(instr))
      MATCH(optimizeOneHotMuxUndef(instr))
      MATCH(liftOneHotMUX(instr))
      break;
    }

    case *HW_ASSUME: {
      MATCH(simplifyAssume(instr))
      break;
    }

    case *HW_FLIP_FLOP:
    case *HW_FLIP_FLOP_SRST: {
      MATCH(simplifyFlipFlopCtrl(instr))
      MATCH(simplifyFlipFlopResets(instr))
      MATCH(findFFLatchResets<FlipFlopIRef>(instr))
      MATCH(simplifyFlipFlopEnable(instr))
      MATCH(findFlipFlopEnables(instr))
      break;
    }

    case *HW_LATCH: {
      MATCH(findFFLatchResets<LatchIRef>(instr))
      MATCH(inferLatch(instr.as<LatchIRef>()))
      break;
    }

    default:
      break;
    }

    if (instr.isOpc(OP_ADD, OP_MUL, OP_AND, OP_OR, OP_XOR)) {
      MATCH(reduceBitWidth(instr))
    }

    if (instr.isOpc(OP_AND, OP_OR)) {
      MATCH(simplifyDeMorgan(instr))

      if (instr.def(0)->as<WireRef>().getNumBits() == 1)
        MATCH(boolExprSimplify(instr))
    }

    if (instr.isOpc(OP_ICMP_EQ, OP_ICMP_NE, /*OP_ICMP_CEQ, OP_ICMP_CNE,
                    OP_ICMP_WEQ, OP_ICMP_WNE, OP_ICMP_CZEQ, OP_ICMP_CZNE,
                    OP_ICMP_CXEQ, OP_ICMP_CXNE,*/
                    OP_ICMP_ULT, OP_ICMP_SLT, OP_ICMP_ULE, OP_ICMP_SLE,
                    OP_ICMP_UGT, OP_ICMP_SGT, OP_ICMP_UGE, OP_ICMP_SGE)) {
      MATCH(reduceBitWidthICMP(instr))
    }

    if (instr.isOpc(HW_CONCAT))
      MATCH(coalesceConcatOfLoads(instr))

    if (instr.isOpc(HW_CONCAT)) {
      MATCH(sinkMUX(instr))
      MATCH(sinkOneHotMUX(instr))
    }

    if (instr.isOpc(HW_INSERT))
      MATCH(fuseInserts(instr.as<InsertIRef>()))

    return false;
  }

  PatBool matchPatternsOnInstr(InstrRef instr) {
    if (config.debugClearCaches) {
      knownBits.clearCache();
      bitAlias.clearCache();
    }
    deriveBits.clearCache();

    currentMatched.clear();
    currentReplaced.clear();

    if (instr.getNumDefs() == 1) {
      if (instr.def(0)->thin().getType() == Any{HW_WIRE, HW_POINTER} &&
          instr.def(0)->as<FatDynObjRef<InstrDefUse>>()->getNumUses() == 0) {
        // DCE unused instruction
        deleteMatchedInstr(instr);
        return PatBool{"deleteDeadInstr"};
      }
    }

    MATCH(manual(instr))

    currentMatched.clear();
    currentReplaced.clear();

#undef MATCH

    return PAT_BOOL(generated(instr));
  }

#undef replaceAllUsesWith

  void newInstrHook(InstrRef ref) {
    for (auto def : ref.defs()) {
      switch (*def->fat().getType()) {
      case *HW_WIRE:
      case *HW_POINTER: {
        auto asDefUseObj = def->as<FatDynObjRef<InstrDefUse>>();
        assert(asDefUseObj->getNumDefs() == 1);
        recomputeAnalysesAtDef(asDefUseObj);
        for (auto use : asDefUseObj->uses())
          worklist.emplace_back(use.instr());
        break;
      }
      default:
        break;
      }
    }

    for (auto op : ref.others())
      if (auto wire = op->dyn_as<WireRef>())
        assert(wire.getNumDefs() == 1);
  }

  void oldInstrHook(InstrRef old, ArrayRef<ObjRef<Instr>> newInstrs) {
    for (auto newInstr : newInstrs)
      copyDebugInfo(old, newInstr);
    HWInstrBuilder build{ctx};
    if (TaggedIRef{old}.get()) {
      for (auto op : old) {

        // delete nested instructions
        if (auto asBlock = op->dyn_as<BlockRef>()) {
          auto range = StableHierBlockRange{asBlock};
          for (auto instr : Range{range}.earlyincr())
            oldInstrHook(instr, {});
        }

        // propagate unused values up the chain
        if (!op.isDef()) {
          if (auto asWire = op->dyn_as<WireRef>();
              asWire && asWire.hasSingleUse() && asWire.hasSingleDef()) {
            auto defI = asWire.getDefI();
            if (!TaggedIRef{defI}.get() && defI.getNumDefs() == 1)
              deleteMatchedInstr(defI);
          } else if (auto asPtr = op->dyn_as<PointerRef>();
                     asPtr && asPtr.hasSingleUse() && asPtr.hasSingleDef()) {
            auto defI = asPtr.getSingleDef()->instr();
            if (!TaggedIRef{defI}.get() && defI.getNumDefs() == 1)
              deleteMatchedInstr(defI);
          }
        }

        if (op.isDef() && Operand::isDefUseOperand(op->thin())) {
          if (op->as<FatDynObjRef<InstrDefUse>>()->getNumDefs() != 1)
            // else we keep and let it be destroyed with the instr
            op.replace(FatDynObjRef<>{nullref});
        }
      }
      build.destroyInstr(old);
    } else {
      // if not explicitly ok to delete, re-inspect
      worklist.emplace_back(old);
    }
  }

  void replacedUseHook(OperandRef replaced) {
    worklist.emplace_back(replaced.instr());
  }

  void anyMatchHook() {
    // bitAlias.clearCache();
    // knownBits.clearCache();
  }

  void runOnInstr(InstrRef instr) {
    if (TaggedIRef{instr}.get())
      return;
    auto lastWorklistSize = worklist.size();

    PatBool result = matchPatternsOnInstr(instr);
    if (!result) {
      assert(worklist.size() == lastWorklistSize &&
             "generated instrs but no match");
      return;
    }

    anyMatchHook();

    DYNO_DBG({
      HWCtxPrinter print(ctx, dbgs());
      dbgs() << result.function << ":\n";

      for (auto instr : currentMatched) {
        dbgs() << (TaggedIRef{instr}.get() ? "< " : "  ");
        print.printInstr(instr, true, false);
      }

      for (size_t i = lastWorklistSize, sz = worklist.size(); i < sz; i++) {
        dbgs() << "> ";
        print.printInstr(worklist[i], true, false);
      }
      if (lastWorklistSize == worklist.size()) {
        if (!currentReplaced.empty()) {
          dbgs() << "> ";
          dumpObj(currentReplaced[0]->fat());
          dbgs() << "\n";
        }
      }
      dbgs() << "\n";
    })

    SmallVec<ObjRef<Instr>, 16> newInstrsV(
        Range{worklist.begin() + lastWorklistSize, worklist.end()});
    for (auto instr : Range{newInstrsV}.resolve(ctx))
      assert(!Range{currentMatched}.find_idx(instr) && "deleting old version");

    if (config.cse) {
      for (auto instr : Range{newInstrsV}.resolve(ctx)) {
        cseMap.findOrInsertCFG(
            instr,
            CallableRef{this, &BindMethod<&InstCombinePass::cfgOldHook>::fv},
            CallableRef{this,
                        &BindMethod<&InstCombinePass::replaceUsesGeneric>::fv},
            true);
      }
    }

    for (size_t i = 0; i < currentMatched.size(); i++) {
      if (ctx.getStore<Instr>().exists(currentMatched[i]))
        oldInstrHook(currentMatched[i], newInstrsV);
    }
    for (auto operand : currentReplaced) {
      if (ctx.getStore<Instr>().exists(operand.instr()))
        replacedUseHook(operand);
    }
    for (auto newInstr : newInstrsV) {
      if (ctx.getStore<Instr>().exists(newInstr))
        newInstrHook(ctx.getStore<Instr>().resolve(newInstr));
    }
  }

  void runOnProcess(ProcessIRef proc) {
    worklist.clear();
    bitAlias.clearCache();
    knownBits.clearCache();
    cseMap.clear();

    auto range = StableHierBlockRange{proc.block()};
    for (auto instr : Range{range}.earlyincr()) {
      if (config.cse) {
        if (cseMap.findOrInsertCFG(
                instr,
                [&](InstrRef old, InstrRef new_) {
                  copyDebugInfo(old, new_);
                  HWInstrBuilder{ctx}.destroyInstr(old);
                },
                [&](FatDynObjRef<InstrDefUse> old, FatDynObjRef<> new_) {
                  old->replaceAllUsesWith(new_);
                },
                true))
          continue;
      }

      worklist.emplace_back(instr);
    }

    while (!worklist.empty()) {
      auto instr = worklist.pop_back_val();
      runOnInstr(instr);
    }
  }

  void runOnBlock(BlockRef block) {
    worklist.clear();
    bitAlias.clearCache();
    knownBits.clearCache();

    for (auto instr : block)
      worklist.emplace_back(instr);
    while (!worklist.empty()) {
      auto instr = worklist.pop_back_val();
      runOnInstr(instr);
    }
  }

  void runOnModule(ModuleIRef mod) {
    for (auto proc : mod.procs<StableBlockIterator>().earlyincr())
      runOnProcess(proc);
  }

public:
  void runOnly(DialectOpcode opc, SmallVecImpl<InstrRef> &&_worklist) {
    this->worklist = std::move(_worklist);
    bitAlias.clearCache();
    knownBits.clearCache();

    while (!worklist.empty()) {
      auto instr = worklist.pop_back_val();
      if (!instr.isOpc(opc))
        continue;
      runOnInstr(instr);
    }
  }

  void runWrapper(auto &&runFunc) {
    for (auto instr : ctx.getStore<Instr>())
      TaggedIRef{instr}.get() = 0;

    ctx.getStore<Instr>().createHooks.emplace_back([&](InstrRef ref) {
      TaggedIRef{ref}.get() = 0;
      worklist.emplace_back(ref);
    });
    ctx.getStore<Instr>().destroyHooks.emplace_back([&](InstrRef ref) {
      worklist.erase(ref);
      cseMap.erase(ref);

      for (auto def : ref.defs()) {
        if (auto asWire = def->dyn_as<WireRef>()) {
          knownBits.replaceAt(asWire, nullref);
          bitAlias.replaceAt(asWire, nullref);
        }
      }
    });

    cseMap.keepLoadStoreOrder = config.cseKeepLoadStoreOrder;
    if (config.cse)
      enableNumbering();

    runFunc();

    ctx.getStore<Instr>().createHooks.pop_back();
    ctx.getStore<Instr>().destroyHooks.pop_back();

    if (config.cse)
      ctx.getCFG().numbering.reset();

    for (auto instr : ctx.getStore<Instr>())
      assert(!TaggedIRef{instr}.get());
  }

  void enableNumbering() {
    ctx.getCFG().numbering.emplace(ctx.getStore<Instr>().numIDs());
    for (auto block : ctx.getStore<Block>()) {
      ctx.getCFG().numbering->renumber(block);
    }
  }

  void run() {
    runWrapper([&]() {
      for (auto mod : ctx.getCtx<HWDialectContext>().activeModules()) {
        runOnModule(mod.iref());
      }
    });
  }
  void runModule(ModuleIRef mod) {
    runWrapper([&]() { runOnModule(mod); });
  }
  void runInstr(InstrRef instr) {
    runWrapper([&]() { runOnInstr(instr); });
  }
  void runBlock(BlockRef block) {
    runWrapper([&]() { runOnBlock(block); });
  }

private:
  void queueDeps(SmallVecImpl<InstrRef> &stack,
                 SmallDenseSet<ObjRef<Instr>> &visited) {
    while (!stack.empty()) {
      auto elem = stack.pop_back_val();
      for (auto use : elem.others().dyn_as<WireRef>()) {
        auto [found, it] = visited.findOrInsert(use.getDefI());
        if (!found)
          stack.emplace_back(use.getDefI());
      }
    }
    worklist = Range{visited}.resolve(ctx);
  }

public:
  void runDeps(BlockRef block) {
    runWrapper([&]() {
      {
        SmallVec<InstrRef, 16> stack(Range{block});
        SmallDenseSet<ObjRef<Instr>> visited(Range{block});
        queueDeps(stack, visited);
      }

      bitAlias.clearCache();
      knownBits.clearCache();
      while (!worklist.empty()) {
        auto instr = worklist.pop_back_val();
        runOnInstr(instr);
      }
    });
  }
  void runDeps(InstrRef instr) {
    runWrapper([&]() {
      {
        SmallVec<InstrRef, 16> stack{instr};
        SmallDenseSet<ObjRef<Instr>> visited;
        visited.insert(instr);
        queueDeps(stack, visited);
      }

      bitAlias.clearCache();
      knownBits.clearCache();
      while (!worklist.empty()) {
        auto instr = worklist.pop_back_val();
        runOnInstr(instr);
      }
    });
  }

  static constexpr auto runFuncs =
      mk_tuple(&InstCombinePass::runModule, &InstCombinePass::runInstr,
               &InstCombinePass::runBlock, &InstCombinePass::run);

public:
  explicit InstCombinePass(Context &ctx)
      : ctx(ctx), cbuild(ConstantBuilder{ctx.getStore<Constant>()}),
        knownBits(ctx), bitAlias(ctx), deriveBits(ctx), loopbackAnalysis(ctx),
        cseMap(ctx) {}
  static InstCombinePass make(Context &ctx) { return InstCombinePass{ctx}; }
};

}; // namespace dyno
