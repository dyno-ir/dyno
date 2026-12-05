#pragma once

#include "dyno/Context.h"
#include "dyno/DestroyMap.h"
#include "dyno/HierBlockIterator.h"
#include "dyno/Instr.h"
#include "dyno/Obj.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/HWInstr.h"
#include "hw/HWPrinter.h"
#include "hw/IDs.h"
#include "hw/Register.h"
#include "hw/analysis/ControlFlow.h"
#include "hw/analysis/SCFTraversal.h"
#include "op/IDs.h"
#include "support/Bits.h"
#include "support/Debug.h"
#include "support/DenseMap.h"
#include "support/DenseMultimap.h"
#include "support/ErrorRecovery.h"
#include "support/RTTI.h"
#include <concepts>
#include <optional>
#include <utility>
namespace dyno {

inline bool checkNumbering(BlockRef block) {
  if (!block.getCFG().numbering)
    return true;
  bool rv = true;
  auto &numbering = *block.getCFG().numbering;
  uint64_t last;
  // dbgs() << "block:\n";
  for (auto [front, instr] : Range{block}.mark_front()) {
    // std::print(dbgs(), "  {:012} ", numbering[instr]);

    if (!front) {
      if (!(last < numbering[instr])) {
        rv = false;
        // dbgs() << "!";
      } else
        ; // dbgs() << " ";
    } else
      ; // dbgs() << " ";
    // dumpInstr(instr);
    last = numbering[instr];
  }
  return rv;
}

class CSEDedupeMap {
public:
  static constexpr const char *debugName = "CSE";
  static constexpr uint32_t debugID = 131; // todo: analysis debug ID assignment

  Context &ctx;
  DenseMultimap<Unhashed<uint32_t>, ObjRef<Instr>> instrDedupeMap;
  ObjMapVec<Instr, uint32_t> instrHashes;

  uint32_t hashOperand(IsThinOperandRef auto operand) {
    return DenseMapInfo<DynObjRef>::getHashValue(operand->thin());
  }
  uint32_t hashTrivia(IsInstrRef auto instr) {
    // todo: incorporate def numBits into the hash
    return DenseMapInfo<DynObjRef>::getHashValue(
        HWInstrRef{instr}.parentProc(ctx));
  }
  uint32_t hashInstr(IsInstrRef auto instr) {
    uint32_t acc = 0;
    acc = hash_combine(acc, hash_u32(instr.getDialectOpcode().raw()));
    for (auto op : instr.others())
      acc = hash_combine(acc, hashOperand(op));
    acc = hash_combine(acc, hashTrivia(instr));
    return acc;
  }

  static bool defIsCompatible(IsFatOperandRef auto lhs,
                              IsFatOperandRef auto rhs) {
    if (lhs->thin().getType() != rhs->thin().getType())
      return false;
    if (lhs->template is<WireRef>() && rhs->template is<WireRef>()) {
      if (*lhs->template as<WireRef>()->numBits !=
          *rhs->template as<WireRef>()->numBits)
        return false;
    }
    if (lhs->template is<RegisterRef>() && rhs->template is<RegisterRef>()) {
      if (*lhs->template as<RegisterRef>()->numBits !=
          *rhs->template as<RegisterRef>()->numBits)
        return false;
    }
    return true;
  }

  bool instrDeepEqual(IsInstrRef auto &lhs, IsInstrRef auto &rhs) {
    if (lhs.getNumOperands() != rhs.getNumOperands())
      return false;
    if (lhs.getNumDefs() != rhs.getNumDefs())
      return false;
    if (lhs.getDialectOpcode() != rhs.getDialectOpcode())
      return false;

    for (size_t i = 0; i < lhs.getNumOthers(); i++)
      if (lhs.other(i)->thin() != rhs.other(i)->thin())
        return false;

    if (HWInstrRef{lhs}.parentProc(ctx) != HWInstrRef{rhs}.parentProc(ctx))
      return false;

    for (size_t i = 0; i < lhs.getNumDefs(); i++)
      if (!defIsCompatible(lhs.def(i), rhs.def(i)))
        return false;

    return true;
  }

public:
  bool keepLoadStoreOrder = false;

  bool ignoreForCSE(InstrRef instr) {
    HWInstrRef cur{instr};
    while (true) {
      auto block = cur.parentBlock(ctx);
      if (!block)
        return true;
      auto def = block.def();
      if (!def)
        return true;
      auto defI = def->instr();
      if (defI.dyn_as<ProcessIRef>())
        break;
      if (defI.dyn_as<FunctionIRef>() || defI.dyn_as<ModuleIRef>())
        return true;
      cur = HWInstrRef{defI};
    }
    return ctx.opcodeInfosIF[instr].flags.noCSE() ||
           instr.isOpc(HW_STORE, HW_STORE_DEFER, HW_ASSERT_DEFER, OP_ASSERT,
                       HW_PRINT_DEFER, HW_PRINT, OP_IF, OP_WHILE, OP_DO_WHILE,
                       OP_FOR, OP_CALL, OP_SWITCH, OP_YIELD, OP_UNYIELD,
                       OP_CASE, OP_CASE_DEFAULT, HW_CASE_Z, HW_CASE_X,
                       HW_COMB_PROCESS_DEF, HW_INIT_PROCESS_DEF,
                       HW_FINAL_PROCESS_DEF, HW_SEQ_PROCESS_DEF,
                       HW_LATCH_PROCESS_DEF, HW_NETLIST_PROCESS_DEF, AIG_OUTPUT,
                       AIG_INPUT) ||
           (keepLoadStoreOrder && instr.isOpc(HW_LOAD));
  }

  auto findOrInsert(InstrRef instr) {
    uint32_t hash = hashInstr(instr);
    auto it = instrDedupeMap.find(hash);
    for (; it != instrDedupeMap.end(); it = instrDedupeMap.find_next(it)) {
      auto otherI = ctx.getStore<Instr>().resolve(it.val());
      assert(otherI.getPtr() && "stale entry");
      if (!instrDeepEqual(instr, otherI))
        continue;
      return std::make_pair(true, it);
    }

    instrHashes.get_ensure(instr) = hash;
    return std::make_pair(false, instrDedupeMap.insert(hash, instr));
  }
  void erase(InstrRef instr) {
    auto hash = instrHashes.get_ensure(instr);
    auto it = instrDedupeMap.find(hash);
    bool found [[maybe_unused]] = false;
    for (; it != instrDedupeMap.end();) {
      if (it.val() == instr) {
        it = instrDedupeMap.erase(it);
#ifdef DYNO_ENABLE_DEBUG
        assert(!found);
        found = true;
        continue;
#else
        return;
#endif
      }
      it = instrDedupeMap.find_next(it);
    }

#ifdef DYNO_ENABLE_DEBUG
    for (auto [k, v] : instrDedupeMap)
      if (v == instr) {
        std::print(std::cout, "missed deleting, old={:x} new={:x}\n",
                   uint32_t(k), hash);
        for (auto def : instr.defs())
          def.replace(FatDynObjRef{nullref});
        dumpInstr(instr);
        assert(0);
      }
#endif
    instrHashes.get_ensure(instr) = 0;
  }

  InstrRef
  findOrInsertCFG(InstrRef instr,
                  std::invocable<InstrRef, InstrRef> auto &&destroyInstrF,
                  std::invocable<FatDynObjRef<InstrDefUse>, FatDynObjRef<>> auto
                      &&replaceUsesF,
                  bool keepNew = false) {
    if (ignoreForCSE(instr))
      return nullref;
    auto [found, it] = findOrInsert(instr);
    if (!found)
      return nullref;
    if (it.val() == instr)
      return nullref;
    auto other = ctx.resolve(it.val());

    assert(HWInstrRef{other}.parentProc(ctx) ==
           HWInstrRef{instr}.parentProc(ctx));

    if (keepNew) {
      it.val() = instr;
      instrHashes.get_ensure(instr) = instrHashes[other];
      instrHashes[other] = 0;
      std::swap(other, instr);
    }

    auto replaceDefs = [&]() {
      for (auto [i, def] : instr.defs().enumerate()) {
        auto newRef = other.def(i)->fat();
        auto oldRef = def->as<FatDynObjRef<InstrDefUse>>();
        assert(Operand::isDefUseOperand(def->thin()));

        SmallVec<InstrRef, 4> uses{oldRef->uses().tf([this](auto use) {
          erase(use.instr());
          return use.instr();
        })};
        replaceUsesF(oldRef, newRef);

        for (auto useI : uses)
          findOrInsertCFG(useI, destroyInstrF, replaceUsesF);
      }
    };
    auto assertComesFirst = [this](InstrRef first, InstrRef second) {
      // check instr comes first, not other
      auto itI = ctx.getCFG()[first];
      auto itO = ctx.getCFG()[second];
      assert(itO.blockRef() == itI.blockRef());
      for (auto it : Range{itO.blockRef()}.no_deref()) {
        assert(it != itO);
        if (it == itI)
          break;
      }
    };
    auto moveOldToNew = [&]() {
      assertComesFirst(instr, other);

      ctx.getCFG()[other].erase();
      ctx.getCFG()[instr].replace(other);
    };

    BlockRef otherBl = HWInstrRef{other}.parentBlock(ctx);
    BlockRef instrBl = HWInstrRef{instr}.parentBlock(ctx);

    // assuming other comes first without numbering
    if (otherBl == instrBl) {
      assert(checkNumbering(otherBl));
      if (ctx.getCFG().numbering) {
        auto &numbering = *ctx.getCFG().numbering;
        assert(numbering[instr] ||
               ctx.getCFG()[instr] == ctx.getCFG()[instr].blockRef().begin());
        assert(numbering[other] ||
               ctx.getCFG()[other] == ctx.getCFG()[other].blockRef().begin());
        if (numbering[instr] < numbering[other])
          moveOldToNew();
        else
          assertComesFirst(other, instr);
      } else {
        assertComesFirst(other, instr);
      }

      DYNO_DBG({
        dbgs() << "merging in same block:\n";
        dumpInstr(instr, ctx);
        dumpInstr(other, ctx);
        dbgs() << "\n";
      })
      replaceDefs();
      destroyInstrF(instr, other);
      return instr;
    }

    auto [block, instrAnc, otherAnc] =
        ControlFlowAnalysis{ctx}.findSharedParentBlockAndInstrs(instr, other);

    if (ctx.getCFG().numbering) {
      assert(checkNumbering(block));
      auto &numbering = *ctx.getCFG().numbering;
      if (numbering[instrAnc] < numbering[otherAnc]) {
        if (other != instrAnc) {
          ctx.getCFG()[other].erase();
          ctx.getCFG()[instrAnc].insertPrev(other);
        }
      } else {
        if (other != otherAnc) {
          ctx.getCFG()[other].erase();
          ctx.getCFG()[otherAnc].insertPrev(other);
        }
      }
    }

    replaceDefs();

    DYNO_DBG({
      dbgs() << "merging in different blocks:\n";
      dumpInstr(instr, ctx);
      dumpInstr(other, ctx);
      dbgs() << "\n";
    })

    destroyInstrF(instr, other);
    return instr;
  }

  void clear() {
    instrDedupeMap.clear();
    instrHashes.clear();
  }

  CSEDedupeMap(Context &ctx) : ctx(ctx) {}
};

class CommonSubexpressionEliminationPass
    : public Pass<CommonSubexpressionEliminationPass> {
  Context &ctx;
  CSEDedupeMap map;
  DestroyMap<Instr> instrDestroy;
  ControlFlowAnalysis controlFlowAnalysis;

public:
#define CONFIG_STRUCT_LAMBDA(FIELD, ENUM)                                      \
  FIELD(bool, differentBlocks, true)                                           \
  FIELD(bool, keepLoadStoreOrder, false)
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

private:
  void runOnInstr(InstrRef instr) {}

  void runOnProcess(ProcessIRef proc) {
    if (config.differentBlocks) {
      map.clear();
      Range range{StableHierBlockRangeIter{proc.block().begin()},
                  StableHierBlockRangeIter{proc.block().end()}};
      for (auto instr : range) {
        if (!map.ignoreForCSE(instr)) {
          runOnInstr(instr);
        }
      }
    } else {
      auto blocks = getSCFBlocksPreorder(proc.block());
      for (auto block : blocks) {
        map.clear();
        for (auto instr : block) {
          if (!map.ignoreForCSE(instr))
            runOnInstr(instr);
        }
      }
    }
  }

  void runOnModule(ModuleIRef mod) {
    for (auto proc : mod.procs())
      runOnProcess(proc);
  }

public:
  void runWrapper(auto &&runFunc) {
    map.keepLoadStoreOrder = config.keepLoadStoreOrder;
    instrDestroy.resize(ctx.getStore<Instr>().numIDs());
    runFunc();
    HWInstrBuilder build{ctx};
    instrDestroy.apply(ctx.getStore<Instr>(),
                       [&](InstrRef ref) { build.destroyInstr(ref); });
    instrDestroy.clear();
  }

  void run() {
    runWrapper([&] {
      for (auto mod : ctx.getCtx<HWDialectContext>().activeModules()) {
        runOnModule(mod.iref());
      }
    });
  }
  void runModule(ModuleIRef mod) {
    runWrapper([&] { runOnModule(mod); });
  }
  void runProcess(ProcessIRef proc) {
    runWrapper([&] { runOnProcess(proc); });
  }

  static constexpr auto runFuncs =
      mk_tuple(&CommonSubexpressionEliminationPass::runProcess,
               &CommonSubexpressionEliminationPass::runModule,
               &CommonSubexpressionEliminationPass::run);

  explicit CommonSubexpressionEliminationPass(Context &ctx)
      : ctx(ctx), map(ctx), controlFlowAnalysis(ctx) {}
  static auto make(Context &ctx) {
    return CommonSubexpressionEliminationPass{ctx};
  }
};

}; // namespace dyno
