#pragma once

#include "dyno/DestroyMap.h"
#include "dyno/Pass.h"
#include "logic/LogicContext.h"
#include "support/SmallVec.h"

namespace dyno {

class MultiGatePass : public Pass<MultiGatePass> {
  Context &ctx;

public:
#define CONFIG_STRUCT_LAMBDA(FIELD, ENUM)                                      \
  FIELD(DialectOpcode, opToMerge, OP_AND)
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

private:
  void runOnGraph(LogicGraphRef graphRef) {
    LogicGraph &graph = graphRef->graph;
    DestroyMap<Instr> destroy;
    destroy.resize(graph.instrs().numIDs());
    Vec<InstrRef> newInstrs;

    for (auto root : Range{graph.block()}.reverse()) {
      if (destroy.isMarked(root) || !root.isOpc(config.opToMerge))
        continue;

      SmallVec<LogicBitRef, 16> operands;
      SmallVec<LogicBitRef, 16> worklist(root.others().as<LogicBitRef>());
      bool change = false;
      while (!worklist.empty()) {
        auto operand = worklist.pop_back_val();

        if (operand.invert() || !operand.hasSingleDef() ||
            graph.getUseCount(operand) != 1 ||
            !operand.defI().isOpc(config.opToMerge)) {
          operands.emplace_back(operand);
          continue;
        }

        auto defI = operand.defI();
        change = true;
        destroy.mark(defI);
        --graph.useCounts[operand.nonInverted()];
        worklist.push_back_range(defI.others().as<LogicBitRef>());
      }

      if (!change)
        continue;

      Range{operands}.sort(
          [](LogicBitRef lhs, LogicBitRef rhs) { return lhs < rhs; });

      destroy.mark(root);

      auto def = root.def(0).as<LogicBitRef>();
      root.def(0).replace(FatDynObjRef{nullref});
      auto newInstr =
          graph.instrs().create(1 + operands.size(), config.opToMerge);
      {
        InstrBuilder ib{newInstr};
        ib.addRef(def).other();
        ib.addRefs(Range{operands});
      }
      graph.blockRef.getCFG()[root].replace(newInstr);
      newInstrs.emplace_back(newInstr);
    }

    destroy.apply(graph.instrs(),
                  [&](InstrRef instr) { graph.ctx.destroyInstr(instr); });

    auto destroyInstrF = [&](InstrRef instr, InstrRef) {
      for (auto op : instr.others())
        --graph.useCounts[op.as<LogicBitRef>()];
      graph.ctx.destroyInstr(instr);
    };
    auto replaceUsesF = [&](FatDynObjRef<InstrDefUse> oldDef,
                            FatDynObjRef<> newDef) {
      auto oldBit = LogicBitRef{
          oldDef.thin(), reinterpret_cast<LogicBit *>(oldDef.getPtr())};
      auto newBit = LogicBitRef{newDef};
      graph.useCounts[newBit] += graph.useCounts[oldBit];
      graph.useCounts[oldBit] = 0;
      for (auto use : oldDef->uses().reverse()) {
        auto useBit = LogicBitRef{use->fat()};
        use.replace(useBit.invert() != oldBit.invert()
                        ? newBit.inverted()
                        : newBit.nonInverted());
      }
    };
    for (auto newInstr : newInstrs)
      graph.dedupeMap.findOrInsertCFG(newInstr, destroyInstrF, replaceUsesF);
  }

public:
  void run() {
    for (auto graph : ctx.getStore<LogicGraphObj>())
      runOnGraph(graph);
  }

  static constexpr auto runFuncs =
      mk_tuple(&MultiGatePass::runOnGraph, &MultiGatePass::run);

  explicit MultiGatePass(Context &ctx) : ctx(ctx) {}
  auto make(Context &ctx) { return MultiGatePass{ctx}; }
};

} // namespace dyno
