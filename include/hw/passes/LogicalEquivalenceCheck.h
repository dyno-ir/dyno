#pragma once

#include "dyno/HierBlockIterator.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "dynomite/DMTBuilder.h"
#include "dynomite/DMTInstr.h"
#include "hw/HWContext.h"
#include "hw/LoadStore.h"
#include "hw/Module.h"
#include "logic/LogicGraph.h"
#include "support/ErrorRecovery.h"

namespace dyno {

class LogicalEquivalenceCheckPass : public Pass<LogicalEquivalenceCheckPass> {
  Context &ctx;
  DMTBuilder build;
  Vec<SATVarRef> bits;
  ObjMapVec<Wire, uint32_t> wireBits;
  ObjMapVec<Register, uint32_t> regBits;
  SmallVec<FatDynObjRef<>, 16> defs;
  SmallVec<FatDynObjRef<>, 16> ops;

  uint32_t addVars(uint32_t numBits) {
    uint32_t base = bits.size();
    for (uint32_t i = 0; i < numBits; ++i)
      bits.push_back(ctx.getStore<SATVar>().create());
    return base;
  }

  uint32_t getWireBits(InstrRef user, WireRef wire) {
    uint32_t base = wireBits.get_ensure(wire);
    if (!base)
      report_fatal_error(ctx, user, "wire used before its def");
    return base;
  }

  void mapPorts(ModuleIRef model, ModuleIRef test) {
    SmallVec<RegisterIRef, 16> modelPorts{model.ports()};
    SmallVec<RegisterIRef, 16> testPorts{test.ports()};
    if (modelPorts.size() != testPorts.size())
      report_fatal_error(ctx, test, "port count differs");
    for (auto [modelPort, testPort] : Range{modelPorts}.zip(testPorts)) {
      if (!modelPort.isOpc(HW_INPUT_REGISTER_DEF, HW_OUTPUT_REGISTER_DEF))
        report_fatal_error(ctx, modelPort, "unsupported port");
      if (modelPort.getDialectOpcode() != testPort.getDialectOpcode() ||
          !modelPort.getNumBits() ||
          !(testPort.getNumBits() == *modelPort.getNumBits()))
        report_fatal_error(ctx, testPort, "port differs");
      if (!modelPort.isOpc(HW_INPUT_REGISTER_DEF))
        continue;
      uint32_t base = addVars(*modelPort.getNumBits());
      build.buildVarDef({bits.data() + base, *modelPort.getNumBits()});
      regBits.get_ensure(modelPort.oref()) = base;
      regBits.get_ensure(testPort.oref()) = base;
    }
  }

  LogicBitRef getOutputBit(LogicGraphOutputIRef out, FatDynObjRef<> val) {
    if (auto bit = val.dyn_as<LogicBitRef>())
      return bit;
    LogicGraph &graph = out.graph()->graph;
    switch (val.as<ConstantRef>().getBit(0)) {
    case FourState::S0:
      return graph.getZero();
    case FourState::S1:
      return graph.getOne();
    default:
      report_fatal_error(ctx, out, "x/z graph output");
    }
  }

  void lowerGraphInput(LogicGraphInputIRef in) {
    uint32_t base = getWireBits(in, in.val());
    defs.clear();
    ops.clear();
    for (OperandRef def : in.defs()) {
      defs.push_back(def->fat());
      def.replace(FatDynObjRef<>{nullref});
    }
    for (uint32_t i = 0; i < in.getNumBits(); ++i)
      ops.push_back(bits[base + i]);
    ops.push_back(in.graph());
    build.buildInstrRaw(LOGIC_GRAPH_INPUT, ArrayRef<FatDynObjRef<>>{defs},
                        ArrayRef<FatDynObjRef<>>{ops});
  }

  void lowerGraphOutput(LogicGraphOutputIRef out) {
    uint32_t base = addVars(out.getNumBits());
    defs.clear();
    ops.clear();
    for (uint32_t i = 0; i < out.getNumBits(); ++i)
      defs.push_back(bits[base + i]);
    ops.push_back(out.graph());
    for (FatDynObjRef<> val : out.values())
      ops.push_back(getOutputBit(out, val));
    build.buildInstrRaw(LOGIC_GRAPH_OUTPUT, ArrayRef<FatDynObjRef<>>{defs},
                        ArrayRef<FatDynObjRef<>>{ops});
    wireBits.get_ensure(out.val()) = base;
  }

  void lowerStore(StoreIRef store) {
    auto wire = store.value().dyn_as<WireRef>();
    if (!wire || store.hasTrigger() || !store.isFullReg() ||
        !store.reg().iref().isOpc(HW_OUTPUT_REGISTER_DEF) ||
        regBits.get_ensure(store.reg()))
      report_fatal_error(ctx, store, "unsupported store");
    uint32_t base = getWireBits(store, wire);
    regBits.get_ensure(store.reg()) = base;
  }

  void lowerProcInstr(InstrRef instr) {
    switch (*instr.getDialectOpcode()) {
    case *HW_LOAD: {
      LoadIRef load{instr};
      if (!load.reg().iref().isOpc(HW_INPUT_REGISTER_DEF) || !load.isFullReg())
        report_fatal_error(ctx, load, "unsupported load");
      uint32_t base = regBits.get_ensure(load.reg());
      wireBits.get_ensure(load.value()) = base;
      break;
    }
    case *HW_STORE:
      lowerStore(instr);
      break;
    case *LOGIC_GRAPH_INPUT:
      lowerGraphInput(instr);
      break;
    case *LOGIC_GRAPH_OUTPUT:
      lowerGraphOutput(instr);
      break;
    default:
      report_fatal_error(ctx, instr, "unsupported instr");
    }
  }

  void lowerModule(ModuleIRef mod) {
    for (InstrRef instr : Range<StableBlockIterator>{mod.block()}.earlyincr()) {
      switch (*instr.getDialectOpcode()) {
      case *HW_INPUT_REGISTER_DEF:
      case *HW_OUTPUT_REGISTER_DEF:
        break;
      case *LOGIC_GRAPH_DEF:
        ctx.getCFG()[instr].erase();
        build.insertInstr(instr);
        break;
      case *HW_COMB_PROCESS_DEF:
        for (InstrRef procInstr : ProcessIRef{instr}.block())
          lowerProcInstr(procInstr);
        break;
      default:
        report_fatal_error(ctx, instr, "unsupported instr");
      }
    }
  }

  void buildMiter(ModuleIRef model, ModuleIRef test) {
    SmallVec<SATVarRef, 16> diffs;
    for (auto [modelPort, testPort] : Range{model.ports()}.zip(test.ports())) {
      if (!modelPort.isOpc(HW_OUTPUT_REGISTER_DEF))
        continue;
      uint32_t modelBase = regBits.get_ensure(modelPort.oref());
      uint32_t testBase = regBits.get_ensure(testPort.oref());
      if (!modelBase)
        report_fatal_error(ctx, modelPort, "output not driven");
      if (!testBase)
        report_fatal_error(ctx, testPort, "output not driven");
      for (uint32_t i = 0; i < *modelPort.getNumBits(); ++i)
        diffs.push_back(
            build.buildGate(OP_XOR, {bits[modelBase + i], bits[testBase + i]}));
    }
    build.buildAssume({build.buildGate(OP_OR, diffs)});
    InstrRef check = build.buildAssertUnsat();
    ctx.getCtx<CoreDialectContext>().instrSourceLocInfo.copyDebugInfo(model,
                                                                      check);
  }

  void checkEquivalence(ModuleIRef model, ModuleIRef test) {
    bits.clear();
    bits.push_back(SATVarRef{});
    wireBits.clear();
    regBits.clear();
    build.setInsertIt(build.buildSATDef().getBody());
    mapPorts(model, test);
    lowerModule(model);
    lowerModule(test);
    buildMiter(model, test);
  }

  ModuleIRef getModelModule(ModuleIRef testModule) {
    SmallVec<ModuleRef, 4> mods(Range{ctx.getStore<Module>()}.filter(
        [](auto mod) { return mod.iref().isOpc(HW_MODULE_DEF); }));
    if (mods.size() != 2)
      report_fatal_error("expected two modules (model and test)");
    auto it = Range{mods}.find(testModule.mod());
    if (it == mods.end())
      report_fatal_error("test module not active?");
    return mods[!(it - mods.begin())].iref();
  }

  void runOnModule(ModuleIRef test) {
    ModuleIRef model = getModelModule(test);
    if (model.mod()->name != test.mod()->name)
      report_fatal_error(ctx, test, "model and test module names differ");
    build.setInsertIt(ctx.getCtx<DMTDialectContext>().problems);
    checkEquivalence(model, test);
    ctx.destroyInstr(model);
    ctx.destroyInstr(test);
  }

public:
  void runModule(ModuleIRef mod) { runOnModule(mod); }

  void run() {
    auto mods = ctx.getCtx<HWDialectContext>().activeModules();
    if (mods.empty())
      return;
    runOnModule((*mods.begin()).iref());
  }

  static constexpr auto runFuncs =
      mk_tuple(&LogicalEquivalenceCheckPass::run,
               &LogicalEquivalenceCheckPass::runModule);

  explicit LogicalEquivalenceCheckPass(Context &ctx) : ctx(ctx), build(ctx) {}
  auto make(Context &ctx) { return LogicalEquivalenceCheckPass{ctx}; }
};

} // namespace dyno
