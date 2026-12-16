#pragma once

#include "logic/LogicContext.h"
#include "logic/IDs.h"
#include "logic/LogicGraph.h"
#include "dyno/Constant.h"
#include "dyno/Context.h"
#include "dyno/Instr.h"
#include "dyno/NewDeleteObjStore.h"
#include "dyno/Obj.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/HWPrinter.h"
#include "hw/HWValue.h"
#include "hw/IDs.h"
#include "hw/LoadStore.h"
#include "hw/Process.h"
#include "op/IDs.h"
#include "support/ArrayRef.h"
#include "support/Debug.h"
#include "support/Utility.h"

namespace dyno {

class AIGBuilder {
  Context &ctx [[maybe_unused]];
  ObjMapVec<Wire, uint32_t> wireToLogicBit;
  Vec<LogicBitRef> wireToLogicBitStorage;

public:
  LogicGraph &graph;
  AIGBuilder(Context &ctx, LogicGraph &graph) : ctx(ctx), graph(graph) {
    wireToLogicBitStorage.emplace_back(graph.getZero());
    wireToLogicBit.resize(ctx.getStore<Wire>().numIDs());
  }

  ArrayRef<LogicBitRef> resolveWire(WireRef wire) {
    if (wireToLogicBit[wire] == 0) {
      DYNO_DBG("AIGBuilder", {
        dbgs() << "undefined wire, def instr:\n";
        dumpInstr(wire.getDefI());
      })
      dyno_unreachable("");
    }
    return ThinArrayRef<LogicBitRef>(wireToLogicBit[wire], *wire.getNumBits())
        .resolve(wireToLogicBitStorage);
  }

  LogicBitRef resolveBit(HWValue val, unsigned bit) {
    if (auto asWire = val.dyn_as<WireRef>()) {
      auto resolved = resolveWire(asWire);
      assert(asWire.getNumBits() == resolved.size());
      return resolved[bit];
    } else if (auto asConst = val.dyn_as<ConstantRef>())
      return (asConst.getBit(bit) == FourState::S1) ? graph.getOne()
                                                    : graph.getZero();
    dyno_unreachable("unknown type");
  }

  void buildBinop(WireRef out, HWValue lhs, HWValue rhs,
                  std::invocable<LogicBitRef, LogicBitRef> auto buildFunc) {
    uint32_t pos = wireToLogicBitStorage.size();
    auto numBits = *lhs.getNumBits();
    for (unsigned i = 0; i < numBits; i++) {
      auto node = buildFunc(resolveBit(lhs, i), resolveBit(rhs, i));
      wireToLogicBitStorage.emplace_back(node);
    }
    wireToLogicBit[out] = pos;
  }

  void buildNOT(WireRef out, HWValue val) {
    uint32_t pos = wireToLogicBitStorage.size();
    for (unsigned i = 0; i < *val.getNumBits(); i++)
      wireToLogicBitStorage.emplace_back(resolveBit(val, i).inverted());
    wireToLogicBit[out] = pos;
  }

  void buildAND(WireRef out, HWValue lhs, HWValue rhs) {
    buildBinop(out, lhs, rhs, [&](LogicBitRef lhs, LogicBitRef rhs) {
      return graph.createAND(lhs, rhs);
    });
  }
  void buildOR(WireRef out, HWValue lhs, HWValue rhs) {
    buildBinop(out, lhs, rhs, [&](LogicBitRef lhs, LogicBitRef rhs) {
      return graph.createOR(lhs, rhs);
    });
  }
  void buildXOR(WireRef out, HWValue lhs, HWValue rhs) {
    buildBinop(out, lhs, rhs, [&](LogicBitRef lhs, LogicBitRef rhs) {
      return graph.createXOR(lhs, rhs);
    });
  }
  void buildXNOR(WireRef out, HWValue lhs, HWValue rhs) {
    buildBinop(out, lhs, rhs, [&](LogicBitRef lhs, LogicBitRef rhs) {
      return graph.createXNOR(lhs, rhs);
    });
  }
  void buildMUX(WireRef out, HWValue sel, HWValue trueV, HWValue falseV) {
    auto selNode = resolveBit(sel, 0);
    buildBinop(out, trueV, falseV, [&](LogicBitRef lhs, LogicBitRef rhs) {
      return graph.createMUX(selNode, lhs, rhs);
    });
  }
  void buildSplice(SpliceIRef instr) {
    uint32_t pos = wireToLogicBitStorage.size();
    assert(instr.isConstantOffs());

    auto val = instr.in()->as<HWValue>();
    auto low = instr.getBase();
    auto len = instr.getLen();
    for (unsigned j = 0; j < len; j++)
      wireToLogicBitStorage.emplace_back(resolveBit(val, low + j));

    wireToLogicBit[instr.def(0)->as<WireRef>()] = pos;
  }
  void buildConcat(InstrRef instr) {
    uint32_t pos = wireToLogicBitStorage.size();
    for (unsigned i = instr.getNumOthers(); i-- > 0;) {
      auto val = instr.other(i)->as<HWValue>();
      for (unsigned j = 0; j < *val.getNumBits(); j++)
        wireToLogicBitStorage.emplace_back(resolveBit(val, j));
    }
    wireToLogicBit[instr.def(0)->as<WireRef>()] = pos;
  }
  void buildInsert(InsertIRef insert) {
    assert(insert.isConstantOffs());

    uint32_t pos = wireToLogicBitStorage.size();
    for (unsigned i = 0; i < insert.getMemoryLen(); i++) {
      if (i >= insert.getBase() && i < insert.getBase() + insert.getLen()) {
        wireToLogicBitStorage.emplace_back(
            resolveBit(insert.val()->as<HWValue>(), i - insert.getBase()));
        continue;
      }
      wireToLogicBitStorage.emplace_back(
          resolveBit(insert.in()->as<HWValue>(), i));
    }
    uint32_t numBits = wireToLogicBitStorage.size() - pos;
    assert(numBits == insert.getMemoryLen());
    wireToLogicBit[insert.out()->as<WireRef>()] = pos;
  }
  void buildRepeat(InstrRef instr) {
    uint32_t pos = wireToLogicBitStorage.size();
    auto val = instr.other(0)->as<HWValue>();
    assert(*instr.def(0)->as<WireRef>().getNumBits() % *val.getNumBits() == 0);
    auto count = *instr.def(0)->as<WireRef>().getNumBits() / *val.getNumBits();
    for (unsigned i = 0; i < count; i++)
      for (unsigned j = 0; j < *val.getNumBits(); j++)
        wireToLogicBitStorage.emplace_back(resolveBit(val, j));
    wireToLogicBit[instr.def(0)->as<WireRef>()] = pos;
  }

  void buildNOP(WireRef out, HWValue in) {
    uint32_t pos = wireToLogicBitStorage.size();
    for (unsigned i = 0; i < *in.getNumBits(); i++)
      wireToLogicBitStorage.emplace_back(resolveBit(in, i));
    wireToLogicBit[out] = pos;
  }

  void buildExtTrunc(WireRef out, WireRef in, bool sign = false) {
    auto inNumBits = *in.getNumBits();
    auto outNumBits = *out.getNumBits();
    wireToLogicBit[out] = wireToLogicBitStorage.size();
    for (unsigned i = 0; i < std::min(inNumBits, outNumBits); i++)
      wireToLogicBitStorage.emplace_back(resolveBit(in, i));
    auto extBit = sign ? resolveBit(in, inNumBits - 1) : graph.getZero();
    for (unsigned i = inNumBits; i < outNumBits; i++)
      wireToLogicBitStorage.emplace_back(extBit);
  }

  bool existingIO(WireRef wire) {
    assert(wire.getNumBits() != 0);
    if (auto it = wireToLogicBit[wire]) {
      auto nodes = ThinArrayRef<LogicBitRef>(it, *wire.getNumBits())
                       .resolve(wireToLogicBitStorage);
      return !nodes.front().nonInverted().hasSingleDef();
    }
    return false;
  }

  MutArrayRef<LogicBitRef> buildInput(WireRef wire) {
    auto numBits = *wire.getNumBits();
    auto arr = ThinArrayRef<LogicBitRef>{(uint32_t)wireToLogicBitStorage.size(),
                                         numBits};
    for (unsigned i = 0; i < numBits; i++)
      wireToLogicBitStorage.emplace_back(graph.createBit());
    wireToLogicBit[wire] = arr.index();
    return arr.resolve(
        MutArrayRef(wireToLogicBitStorage.begin(), wireToLogicBitStorage.end()));
  }
  auto buildOutput(HWValue wire) {
    SmallVec<LogicBitRef, 4> arr;
    auto nodes = resolveWire(wire.as<WireRef>());
    for (auto node : nodes)
      arr.emplace_back(node);
    return arr;
  }
};

class AIGConstructPass : public Pass<AIGConstructPass> {
  Context &ctx;
  HWInstrBuilder build;
  LogicGraphRef graphRef;
  ObjMapVec<Instr, bool> destroyMap;
  ObjMapVec<Wire, bool> isInputWire;

  void buildAIGInputInstr(WireRef wire, AIGBuilder &abuild) {
    assert(!abuild.existingIO(wire));

    isInputWire.get_ensure(wire) = 1;

    auto arr = abuild.buildInput(wire);
    auto ibuild = build.buildInstrRaw(LOGIC_GRAPH_INPUT, arr.size() + 2);
    for (auto ref : arr)
      ibuild.addRef(ref);
    ibuild.other();
    ibuild.addRef(wire);
    ibuild.addRef(graphRef);
  }

  void buildAIGOutputInstr(WireRef wire, AIGBuilder &abuild) {
    if (isInputWire.get_ensure(wire))
      return;
    if (wire.getSingleDef()->instr().isOpc(LOGIC_GRAPH_OUTPUT))
      return;

    wire.getSingleDef()->replace(FatDynObjRef{nullref});

    auto arr = abuild.buildOutput(wire);
    auto ibuild = build.buildInstrRaw(LOGIC_GRAPH_OUTPUT, arr.size() + 2);
    ibuild.addRef(wire);
    ibuild.other();
    ibuild.addRef(graphRef);
    for (auto ref : arr)
      ibuild.addRef(ref);
  }

  void handleInstr(InstrRef instr, AIGBuilder &abuild) {
    switch (*instr.getDialectOpcode()) {
    case *LOGIC_GRAPH_INPUT:
    case *LOGIC_GRAPH_OUTPUT:
      dyno_unreachable("unreachable in forward pass");

    default: {
      build.setInsertPoint(instr);
      for (auto use : instr.others()) {
        if (auto asWire = use->dyn_as<WireRef>())
          buildAIGOutputInstr(asWire, abuild);
      }

      build.insert = std::next(build.insert);

      for (auto def : instr.defs()) {
        if (auto asWire = def->dyn_as<WireRef>())
          buildAIGInputInstr(asWire, abuild);
      }
      return;
    }

    case *OP_AND: {
      assert(instr.getNumOperands() == 3);
      abuild.buildAND(instr.def(0)->as<WireRef>(),
                      instr.other(0)->as<HWValue>(),
                      instr.other(1)->as<HWValue>());
      break;
    }
    case *OP_OR: {
      assert(instr.getNumOperands() == 3);
      abuild.buildOR(instr.def(0)->as<WireRef>(), instr.other(0)->as<HWValue>(),
                     instr.other(1)->as<HWValue>());
      break;
    }
    case *OP_XOR: {
      assert(instr.getNumOperands() == 3);
      abuild.buildXOR(instr.def(0)->as<WireRef>(),
                      instr.other(0)->as<HWValue>(),
                      instr.other(1)->as<HWValue>());
      break;
    }
    case *OP_NOT: {
      abuild.buildNOT(instr.def(0)->as<WireRef>(),
                      instr.other(0)->as<HWValue>());
      break;
    }
    case *HW_MUX: {
      assert(instr.getNumOperands() == 4);
      abuild.buildMUX(
          instr.def(0)->as<WireRef>(), instr.other(0)->as<HWValue>(),
          instr.other(1)->as<HWValue>(), instr.other(2)->as<HWValue>());
      break;
    }

    case *HW_SPLICE:
      abuild.buildSplice(instr);
      break;
    case *HW_REPEAT:
      abuild.buildRepeat(instr);
      break;
    case *HW_CONCAT:
      abuild.buildConcat(instr);
      break;
    case *HW_INSERT:
      abuild.buildInsert(instr);
      break;

    case *OP_TRUNC:
    case *OP_ANYEXT:
    case *OP_SEXT:
    case *OP_ZEXT: {
      abuild.buildExtTrunc(instr.def(0)->as<WireRef>(),
                           instr.other(0)->as<WireRef>(), instr.isOpc(OP_SEXT));
      break;
    }
    }
    destroyMap[instr] = 1;
  }

  void runOnProc(ProcessIRef proc) {
    graphRef = ctx.getStore<LogicGraphObj>().create(ctx.getCtx<CoreDialectContext>().symbols);

    AIGBuilder abuild{ctx, graphRef->graph};

    HWInstrBuilder graphBuild{ctx, proc};
    graphBuild.buildInstrRaw(LOGIC_GRAPH_DEF, 1).addRef(graphRef);

    build.setInsertPoint(proc.block().begin());

    for (auto instr : Range{proc.block()}.earlyincr())
      handleInstr(instr, abuild);

    graphRef.rebuildCaches();
  }

  void runOnModule(ModuleIRef module) {
    for (auto proc : module.procs())
      runOnProc(proc);
  }

public:
  void runWrapper(auto &&runFunc) {
    destroyMap.clear();
    destroyMap.resize(ctx.getStore<Instr>().numIDs());
    ctx.getStore<Instr>().createHooks.emplace_back(
        [&](InstrRef ref) { destroyMap.get_ensure(ref) = 0; });

    runFunc();

    ctx.getStore<Instr>().createHooks.pop_back();
    for (auto [obj, destroy] : destroyMap) {
      if (!destroy || !ctx.getStore<Instr>().exists(obj))
        continue;
      build.destroyInstr(ctx.getStore<Instr>().resolve(obj));
    }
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

  static constexpr auto runFuncs =
      mk_tuple(&AIGConstructPass::runModule, &AIGConstructPass::run);

  auto make(Context &ctx) { return AIGConstructPass(ctx); }
  explicit AIGConstructPass(Context &ctx) : ctx(ctx), build(ctx) {}
};

}; // namespace dyno
