#pragma once

#include "dyno/HierBlockIterator.h"
#include "dyno/Pass.h"
#include "dynomite/DMTBuilder.h"
#include "dynomite/IncrementalSAT.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/LUT.h"
#include "hw/Module.h"
#include "logic/LogicGraph.h"
#include "logic/passes/LogicSim.h"
#include "support/Bits.h"
#include "support/ErrorRecovery.h"
#include "support/TruthTable.h"

namespace dyno {

// Based on:
// W. Haaswijk, "SAT-Based Exact Synthesis for Multi-Level Logic Networks",
// PhD thesis no. 9404, EPFL, 2019
class ExactSynthesisPass : public Pass<ExactSynthesisPass> {
public:
#define CONFIG_STRUCT_LAMBDA(FIELD, ENUM)                                      \
  FIELD(uint32_t, maxGates, 16)                                                \
  FIELD(bool, orderFanIns, true)                                               \
  FIELD(bool, allGatesUsed, true)                                              \
  FIELD(bool, noReapplication, true)                                           \
  FIELD(bool, colexOrder, true)                                                \
  FIELD(bool, colexOperators, true)                                            \
  FIELD(bool, orderSymmetricInputs, true)                                      \
  FIELD(bool, noDupe, false)                                                   \
  FIELD(bool, minimizeDepth, true)                                             \
  FIELD(bool, minimizeSecondary, true)                                         \
  FIELD(bool, keepAll, false)                                                  \
  ENUM(gateSet, XAIG, XAIG, AIG, MIG, XMIG, MUX, MAJ_MUX, MUX_XOR)
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

private:
  // Each Gate is represented structurally and functionally:
  // structurally:
  // - one-hot fan-in mux per input (a.sel, b.sel)
  // - entries of the 2-input tt that is implemented by the gate (func)
  // functionally: simulate the "global" tt of the graph at the inputs and
  // outputs of the gate. This TT contains rows for all combinations of primary
  // inputs of the gate graph.
  // - One global tt for each input (a.tt, b.tt)
  // - One global tt for each output (ttOut)
  struct FanIn {
    // One-hot selection vars for each input
    // (one var for each primary input and prev gate)
    SmallVec<SATVarRef, 16> sel;
    // Sequential prefix count of sel
    SmallVec<SATVarRef, 16> prefixCount;
    // Vars representing the input entries of the global TT at this input of the
    // gate.
    SmallVec<SATVarRef, 64> tt;
  };

  struct Gate {
    SmallVec<FanIn, 3> fanIns;
    // Output entries of the n-input tt that is implemented by this gate.
    // For 2 inputs (ab) 00, 01, 10, 11. In canonical form: 00 is always forced
    // to 0, so this only has 3 vars for the inputs 01, 10, 11
    SmallVec<SATVarRef, 7> func;
    // Vars representing the output entries of the global TT after this gate
    SmallVec<SATVarRef, 64> ttOut;
    SATVarRef matchTruth;
    SATVarRef secondary;
    SmallVec<SATVarRef, 16> depth;
    SATVarRef out;

    uint32_t getNode() const { return fanIns[0].sel.size(); }

    auto funcs() const {
      return Range{func}.transform([](size_t i, SATVarRef var) {
        return std::pair{uint32_t(i + 1), var};
      });
    }

    void pushNegFuncLits(SmallVecImpl<SATLit> &lits, TruthTable table) const {
      for (auto [row, var] : funcs())
        lits.push_back(table.term(row) ? -var.getLit() : var.getLit());
    }
  };

  struct GateFunc {
    TruthTable table;
    DialectOpcode opc;
    NPNTransform npn;
  };

  Context &ctx;
  DMTBuilder build;
  IncrementalSAT sat;

  LUTInstrRef lut{nullref};
  uint32_t numInputs = 0;
  uint32_t numLeaves = 0;
  uint32_t arity = 2;
  bool distinctFanIns = true;
  CareTruthTable globalTruth;
  Vec<Gate> gates;
  LogicGraphOutputIRef graphOut{nullref};
  SmallVec<LogicBitRef, 8> bestOuts;
  SmallVec<LogicBitRef, 16> leafNodes;
  SmallVec<std::pair<unsigned, unsigned>, 16> symmetricInputs;
  SmallVec<DialectOpcode, 2> allowedOpcs;
  SmallVec<GateFunc, 8> allowedFuncs;

  const GateFunc *findFunc(TruthTable table) {
    auto it = Range{allowedFuncs}.find_if(
        [&](const GateFunc &func) { return func.table == table; });
    return it == allowedFuncs.end() ? nullptr : &*it;
  }

  FanIn buildFanIn() {
    FanIn fanIn;
    build.buildVars(fanIn.sel, numLeaves + gates.size());
    build.buildVars(fanIn.tt, TruthTable::size(numInputs));
    uint32_t numSel = fanIn.sel.size();
    SATSeqCounterIRef counter = build.buildSeqCounter(2, fanIn.sel);
    build.buildClauseDef({counter.getAtLeast(1, numSel).getLit()});
    build.buildClauseDef({-counter.getAtLeast(2, numSel).getLit()});
    for (uint32_t ins = 1; ins <= numSel; ++ins)
      fanIn.prefixCount.push_back(counter.getAtLeast(1, ins));
    // Force output tt from prev gate to match input tt of this gate
    for (auto [node, selected] : Range{fanIn.sel}.enumerate()) {
      SATLit selLit = selected.getLit();
      for (auto [row, val] : Range{fanIn.tt}.enumerate()) {
        SATLit valLit = val.getLit();
        if (node < numLeaves) {
          bool inVal = node < numInputs && TruthTable::identity(node).term(row);
          build.buildClauseDef({-selLit, inVal ? valLit : -valLit});
          continue;
        }
        SATLit nodeLit = gates[node - numLeaves].ttOut[row].getLit();
        build.buildClauseDef({-selLit, -valLit, nodeLit});
        build.buildClauseDef({-selLit, valLit, -nodeLit});
      }
    }
    return fanIn;
  }

  void encodeFunc(Gate &gate) {
    build.buildVars(gate.func, TruthTable::size(arity) - 1);
    if (allowedOpcs.size() > 1)
      gate.secondary = build.buildVar();
    SmallVec<SATLit, 8> lits;
    // Forbid all TTs not allowed by allowedOpcs
    for (uint32_t raw = 0; raw < (1u << TruthTable::size(arity)); raw += 2) {
      TruthTable table = TruthTable(raw).replicate(arity);
      const GateFunc *func = findFunc(table);
      if (func && func->opc == allowedOpcs[0])
        continue;
      lits.clear();
      gate.pushNegFuncLits(lits, table);
      if (func)
        lits.push_back(gate.secondary.getLit());
      build.buildClauseDef(lits);
    }
    // Let the func tt control the global truth table of this gate
    build.buildVars(gate.ttOut, TruthTable::size(numInputs));
    for (uint32_t row = 0; row < gate.ttOut.size(); ++row) {
      lits.clear();
      for (FanIn &fanIn : gate.fanIns)
        lits.push_back(fanIn.tt[row].getLit());
      SATLit outLit = gate.ttOut[row].getLit();
      lits.push_back(-outLit);
      build.buildClauseDef(lits);
      for (auto [funcRow, funcVar] : gate.funcs()) {
        lits.clear();
        for (auto [i, fanIn] : Range{gate.fanIns}.enumerate()) {
          SATLit inLit = fanIn.tt[row].getLit();
          lits.push_back(TruthTable::identity(i).term(funcRow) ? -inLit
                                                               : inLit);
        }
        lits.push_back(-outLit);
        lits.push_back(funcVar.getLit());
        build.buildClauseDef(lits);
        lits.end()[-2] = outLit;
        lits.back() = -funcVar.getLit();
        build.buildClauseDef(lits);
      }
    }
  }

  void encodeOutput(Gate &gate) {
    SmallVec<SATVarRef, 64> matchTruth;
    SmallVec<SATVarRef, 64> matchInverted;
    for (auto [row, val] : Range{gate.ttOut}.enumerate()) {
      if (globalTruth.isDC(row))
        continue;
      bool bit = globalTruth.truth.term(row);
      matchTruth.push_back(bit ? val : val.negated());
      matchInverted.push_back(bit ? val.negated() : val);
    }
    gate.matchTruth = build.buildGate(OP_AND, matchTruth);
    gate.out = build.buildGate(
        OP_OR, {gate.matchTruth, build.buildGate(OP_AND, matchInverted)});
  }

  void encodeOrderFanIns(Gate &gate) {
    if (!config.orderFanIns)
      return;
    for (uint32_t i = 1; i < arity; ++i)
      for (uint32_t node = !distinctFanIns; node < gate.getNode(); ++node)
        build.buildClauseDef(
            {-gate.fanIns[i - 1].sel[node].getLit(),
             -gate.fanIns[i].prefixCount[node - !distinctFanIns].getLit()});
  }

  void encodeDepth(Gate &gate) {
    if (!config.minimizeDepth)
      return;
    build.buildUnaryCounter(gate.depth, gates.size() + 1);
    build.buildClauseDef({gate.depth[0].getLit()});
    for (FanIn &fanIn : gate.fanIns)
      for (auto [i, prev] : Range{gates}.enumerate())
        for (auto [level, prevDepth] : Range{prev.depth}.enumerate())
          build.buildClauseDef({-fanIn.sel[numLeaves + i].getLit(),
                                -prevDepth.getLit(),
                                gate.depth[level + 1].getLit()});
  }

  auto prevGates() { return Range{gates}.drop_back(); }

  void encodeAllGatesUsed() {
    if (!config.allGatesUsed)
      return;
    SmallVec<SATLit, 32> lits;
    for (Gate &used : prevGates()) {
      lits.clear();
      lits.push_back(-gates.back().out.getLit());
      for (Gate &user : Range{&used + 1, gates.end()})
        for (FanIn &fanIn : user.fanIns)
          lits.push_back(fanIn.sel[used.getNode()].getLit());
      build.buildClauseDef(lits);
    }
  }

  void encodeNoReapplication(Gate &user) {
    if (!config.noReapplication || arity != 2)
      return;
    if (!config.orderFanIns)
      report_fatal_error("noReapplication requires orderFanIns");
    for (Gate &used : prevGates()) {
      SATLit usesGate = user.fanIns[1].sel[used.getNode()].getLit();
      for (uint32_t node = 0; node < used.getNode(); ++node) {
        SATLit selA = user.fanIns[0].sel[node].getLit();
        for (FanIn &fanIn : used.fanIns)
          build.buildClauseDef({-usesGate, -selA, -fanIn.sel[node].getLit()});
      }
    }
  }

  void encodeColexFanIn(Gate &cur, Gate &next, uint32_t pos, uint32_t end,
                        SmallVecImpl<SATLit> &lits) {
    FanIn &curIn = cur.fanIns[pos];
    FanIn &nextIn = next.fanIns[pos];
    size_t base = lits.size();
    for (uint32_t node = 1; node < end; ++node) {
      lits.push_back(-curIn.sel[node].getLit());
      lits.push_back(-nextIn.prefixCount[node - 1].getLit());
      build.buildClauseDef(lits);
      if (pos) {
        lits.back() = -nextIn.sel[node].getLit();
        encodeColexFanIn(cur, next, pos - 1, node + !distinctFanIns, lits);
      }
      lits.downsize(base);
    }
  }

  void encodeColexOrder(Gate &gate) {
    if (!config.colexOrder || gates.size() < 2)
      return;
    if (!config.orderFanIns)
      report_fatal_error("colexOrder requires orderFanIns");
    Gate &prev = gates.end()[-2];
    SmallVec<SATLit, 6> lits;
    encodeColexFanIn(prev, gate, arity - 1, prev.getNode(), lits);
  }

  SATLit encodeEq(ArrayRef<SATVarRef> lhs, ArrayRef<SATVarRef> rhs) {
    SATLit eq = build.buildVar().getLit();
    for (auto [i, lhsVar] : Range{lhs}.enumerate())
      build.buildClauseDef({eq, -lhsVar.getLit(), -rhs[i].getLit()});
    return eq;
  }

  void encodeOperatorPairs(Gate &cur, Gate &next, bool onlyDupes) {
    SmallVec<SATLit, 24> lits;
    for (auto [curIn, nextIn] : Range{cur.fanIns}.zip(next.fanIns))
      lits.push_back(-encodeEq(curIn.sel, nextIn.sel));
    for (const GateFunc &curFunc : allowedFuncs) {
      for (const GateFunc &nextFunc : allowedFuncs) {
        if (nextFunc.table.raw(arity) > curFunc.table.raw(arity) ||
            (onlyDupes && nextFunc.table != curFunc.table))
          continue;
        lits.downsize(arity);
        cur.pushNegFuncLits(lits, curFunc.table);
        next.pushNegFuncLits(lits, nextFunc.table);
        build.buildClauseDef(lits);
      }
    }
  }

  void encodeColexOperators(Gate &gate) {
    if (!config.colexOperators || gates.size() < 2)
      return;
    encodeOperatorPairs(gates.end()[-2], gate, false);
  }

  void encodeNoDupe(Gate &gate) {
    if (!config.noDupe)
      return;
    for (Gate &prev : prevGates())
      encodeOperatorPairs(prev, gate, true);
  }

  void encodeOrderSymmetricInputs(Gate &gate) {
    if (!config.orderSymmetricInputs)
      return;
    SmallVec<SATLit, 32> lits;
    for (auto [lo, hi] : symmetricInputs) {
      for (FanIn &hiIn : gate.fanIns) {
        lits.clear();
        lits.push_back(-hiIn.sel[hi].getLit());
        for (FanIn &loIn : gate.fanIns)
          if (&loIn != &hiIn)
            lits.push_back(loIn.sel[lo].getLit());
        for (Gate &prev : prevGates())
          for (FanIn &prevIn : prev.fanIns)
            lits.push_back(prevIn.sel[lo].getLit());
        build.buildClauseDef(lits);
      }
    }
  }

  void buildGate() {
    if (gates.size() == config.maxGates)
      report_fatal_error(ctx, lut, "no solution <= maxGates");
    Gate gate;
    for (uint32_t i = 0; i < arity; ++i)
      gate.fanIns.push_back(buildFanIn());
    encodeOrderFanIns(gate);
    encodeFunc(gate);
    encodeOutput(gate);
    encodeDepth(gate);
    Gate &cur = gates.emplace_back(std::move(gate));
    encodeAllGatesUsed();
    encodeNoReapplication(cur);
    encodeColexOrder(cur);
    encodeColexOperators(cur);
    encodeOrderSymmetricInputs(cur);
    encodeNoDupe(cur);
  }

  const GateFunc &getFunc(Gate &gate) {
    TruthTable table;
    for (auto [row, var] : gate.funcs())
      if (sat.value(var))
        table.term(row).set();
    return *findFunc(table.replicate(arity));
  }

  LogicBitRef getFanIn(ArrayRef<LogicBitRef> nodes, FanIn &fanIn) {
    auto selected =
        Range{fanIn.sel}.find_if([&](SATVarRef var) { return sat.value(var); });
    assert(selected != fanIn.sel.end());
    return nodes[selected - fanIn.sel.begin()];
  }

  bool isSecondary(Gate &gate) { return getFunc(gate).opc != allowedOpcs[0]; }

  bool refineDepth(uint32_t height, SmallVecImpl<SATLit> &lits) {
    if (!config.minimizeDepth)
      return false;
    SmallVecImpl<SATVarRef> &depth = gates.back().depth;
    if (height < depth.size())
      build.buildClauseDef({-depth[height].getLit()});
    if (height <= globalTruth.findMinDepth(numInputs, arity))
      return false;
    lits.push_back(-depth[height - 1].getLit());
    return true;
  }

  bool refineSecondary(SmallVecImpl<SATLit> &lits) {
    if (!config.minimizeSecondary)
      return false;
    size_t base = lits.size();
    for (Gate &gate : gates)
      if (isSecondary(gate))
        lits.push_back(-gate.secondary.getLit());
    return lits.size() > base;
  }

  SATResult solve() {
    build.buildAssume({gates.back().out});
    return sat.solve();
  }

  LogicBitRef buildGraphGate(LogicGraph &graph, ArrayRef<LogicBitRef> nodes,
                             Gate &gate) {
    const GateFunc &func = getFunc(gate);
    std::array<LogicBitRef, 3> ins;
    for (auto [i, fanIn] : Range{gate.fanIns}.enumerate()) {
      LogicBitRef in = getFanIn(nodes, fanIn);
      ins[func.npn.perm[i]] =
          bit_select(func.npn.inNeg, i) ? in.inverted() : in;
    }
    LogicBitRef node =
        graph.createGate(func.opc, ArrayRef<LogicBitRef>{ins.data(), arity});
    return func.npn.outNeg ? node.inverted() : node;
  }

  LogicBitRef buildGraphInput(HWInstrBuilder &hwBuild, LogicGraphRef graphRef,
                              HWValue in) {
    LogicGraph &graph = graphRef->graph;
    if (auto asConst = in.dyn_as<ConstantRef>())
      return asConst.getBit(0) == FourState::S1 ? graph.getOne()
                                                : graph.getZero();
    LogicBitRef bit = graph.createBit();
    hwBuild.buildInstrRaw(LOGIC_GRAPH_INPUT, 3)
        .addRef(bit)
        .other()
        .addRef(in.as<WireRef>())
        .addRef(graphRef);
    return bit;
  }

  void emitGraphIO() {
    InstrRef top = lut;
    for (InstrRef parent = lut.parentBlock(ctx).defI();
         !parent.is<ModuleIRef>();
         parent = HWInstrRef{parent}.parentBlock(ctx).defI())
      top = parent;
    LogicGraphRef graphRef = ctx.getStore<LogicGraphObj>().create(
        ctx.getCtx<CoreDialectContext>().symbols);
    HWInstrBuilder{ctx, top}.buildInstrRaw(LOGIC_GRAPH_DEF, 1).addRef(graphRef);

    HWInstrBuilder hwBuild{ctx, lut};
    SmallVec<HWValue, 8> ins{lut.inputs().reverse()};
    leafNodes.clear();
    for (HWValue in : ins) {
      size_t first = Range{ins}.find(in) - ins.begin();
      leafNodes.push_back(first < leafNodes.size()
                              ? leafNodes[first]
                              : buildGraphInput(hwBuild, graphRef, in));
    }
    if (numLeaves > numInputs)
      leafNodes.push_back(graphRef->graph.getZero());

    WireRef outWire = lut.output();
    lut.def().replace(FatDynObjRef<>{nullref});
    graphOut = hwBuild.buildInstrRaw(LOGIC_GRAPH_OUTPUT, 3)
                   .addRef(outWire)
                   .other()
                   .addRef(graphRef)
                   .addRef(graphRef->graph.getZero())
                   .instr();
  }

  LogicBitRef emitLogicGraph() {
    if (!graphOut)
      emitGraphIO();
    LogicGraph &graph = graphOut.graph()->graph;
    SmallVec<LogicBitRef, 16> nodes{Range{leafNodes}};
    for (Gate &gate : gates)
      nodes.push_back(buildGraphGate(graph, nodes, gate));
    LogicBitRef out = graph.getZero();
    bool negated = false;
    if (!gates.empty()) {
      out = nodes.back();
      negated = !sat.value(gates.back().matchTruth);
    } else if (std::optional<bool> value = globalTruth.findConst()) {
      negated = *value;
    } else if (auto identity = globalTruth.findIdentity(numInputs)) {
      out = nodes[identity->first];
      negated = identity->second;
    }
    return negated ? out.inverted() : out;
  }

  void synthesizeSAT() {
    if (globalTruth.findConst() || globalTruth.findIdentity(numInputs)) {
      bestOuts.push_back(emitLogicGraph());
      return;
    }
    symmetricInputs = globalTruth.findSymmetric(numInputs);
    sat.begin(build, lut);
    std::pair<uint32_t, uint32_t> bestCost{UINT32_MAX, UINT32_MAX};
    buildGate();
    while (true) {
      if (solve() != SATResult::Sat) {
        if (!bestOuts.empty())
          break;
        buildGate();
        continue;
      }
      LogicBitRef out = emitLogicGraph();
      uint32_t height = graphOut.graph()->graph.getHeight(out);
      std::pair<uint32_t, uint32_t> cost{
          config.minimizeDepth ? height : 0,
          uint32_t(Range{gates}.count_if(
              [&](Gate &gate) { return isSecondary(gate); }))};
      if (cost < bestCost) {
        bestOuts.push_back(out);
        bestCost = cost;
      }
      SmallVec<SATLit, 16> lits;
      bool depthLeft = refineDepth(height, lits);
      bool secondaryLeft = refineSecondary(lits);
      if (!depthLeft && !secondaryLeft)
        break;
      build.buildClauseDef(lits);
    }
    sat.end();
  }

  void synthesize() {
    std::optional<CareTruthTable> truth = lut.getTruthTable();
    if (!truth)
      report_fatal_error(ctx, lut, "unsupported truth table");
    numInputs = lut.inputs().size();
    numLeaves = numInputs + (arity > 2);
    globalTruth = *truth;
    gates.clear();
    bestOuts.clear();
    graphOut = LogicGraphOutputIRef{nullref};
    synthesizeSAT();
    graphOut.other(1).replace(bestOuts.back());
    graphOut.graph().rebuildCaches();
    if (!config.keepAll)
      graphOut.graph()->graph.removeDeadGates();
    ctx.destroyInstr(lut);
    lut = LUTInstrRef{nullref};
  }

  SmallVec<DialectOpcode, 2> getAllowedOpcs() {
    switch (config.gateSet) {
    case Config::XAIG:
      return {OP_AND, OP_XOR};
    case Config::AIG:
      return {OP_AND};
    case Config::MIG:
      return {LOGIC_MAJ};
    case Config::XMIG:
      return {LOGIC_MAJ, OP_XOR};
    case Config::MUX:
      return {LOGIC_MUX};
    case Config::MUX_XOR:
      return {LOGIC_MUX, OP_XOR};
    case Config::MAJ_MUX:
      return {LOGIC_MAJ, LOGIC_MUX};
    }
    dyno_unreachable("invalid gate set");
  }

  void initGateSet() {
    allowedOpcs = getAllowedOpcs();
    bool hasMUX = Range{allowedOpcs}.contains(LOGIC_MUX);
    arity = hasMUX || Range{allowedOpcs}.contains(LOGIC_MAJ) ? 3 : 2;
    distinctFanIns = !hasMUX;
    SmallVec<TruthTable::truth_t, 3> inTTs;
    for (uint32_t i = 0; i < arity; ++i)
      inTTs.push_back(TruthTable::identity(i).raw());
    allowedFuncs.clear();
    for (DialectOpcode opc : allowedOpcs) {
      TruthTable base{LogicSim<TruthTable::truth_t>::apply(opc, inTTs)};
      NPNTransform::forEach(base, arity,
                            [&](TruthTable table, const NPNTransform &npn) {
                              if (!table.term(0) && !findFunc(table))
                                allowedFuncs.push_back({table, opc, npn});
                            });
    }
  }

public:
  void runModule(ModuleIRef mod) {
    initGateSet();
    SmallVec<LUTInstrRef, 4> luts;
    for (InstrRef instr : HierBlockRange{mod.block()})
      if (auto asLUT = instr.dyn_as<LUTInstrRef>())
        luts.push_back(asLUT);
    for (LUTInstrRef cur : luts) {
      lut = cur;
      synthesize();
    }
  }

  void run() {
    for (auto mod : ctx.getCtx<HWDialectContext>().activeModules())
      runModule(mod.iref());
  }

  static constexpr auto runFuncs =
      mk_tuple(&ExactSynthesisPass::run, &ExactSynthesisPass::runModule);

  explicit ExactSynthesisPass(Context &ctx) : ctx(ctx), build(ctx), sat(ctx) {}
  auto make(Context &ctx) { return ExactSynthesisPass{ctx}; }
};

} // namespace dyno
