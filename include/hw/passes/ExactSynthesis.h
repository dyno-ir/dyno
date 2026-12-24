#pragma once

#include "dyno/HierBlockIterator.h"
#include "dyno/Pass.h"
#include "dynomite/DMTBuilder.h"
#include "dynomite/DMTInstr.h"
#include "dynomite/passes/LowerTseitin.h"
#include "dynomite/passes/SATSolver.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/LUT.h"
#include "hw/Module.h"
#include "logic/LogicGraph.h"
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
  FIELD(bool, noDupe, false)
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

private:
  static constexpr uint32_t maxInputs = 5;

  struct FanIn {
    SmallVec<SATVarRef, 16> sel;
    SmallVec<SATVarRef, 16> prefixCount;
    SATVarRef neg;
  };

  struct Gate {
    FanIn a;
    FanIn b;
    SmallVec<SATVarRef, 64> rows;
    SATVarRef matchTruth;
    SATVarRef out;

    uint32_t getNode() const { return a.sel.size(); }
  };

  Context &ctx;
  DMTBuilder build;
  LowerTseitinPass tseitin;
  SATSolverPass solver;
  Vec<Gate> gates;
  SmallVec<std::pair<unsigned, unsigned>, 16> symmetricInputs;

  void addVars(SmallVecImpl<SATVarRef> &vars, uint32_t num) {
    for (uint32_t i = 0; i < num; ++i)
      vars.push_back(ctx.getStore<SATVar>().create());
    build.buildVarDef(vars);
  }

  void encodeOneHot(FanIn &fanIn) {
    uint32_t numIns = fanIn.sel.size();
    SATSeqCounterIRef counter = build.buildSeqCounter(2, fanIn.sel);
    build.buildClauseDef({counter.getAtLeast(1, numIns).getLit()});
    build.buildClauseDef({-counter.getAtLeast(2, numIns).getLit()});
    for (uint32_t ins = 1; ins <= numIns; ++ins)
      fanIn.prefixCount.push_back(counter.getAtLeast(1, ins));
  }

  void encodeFanIn(FanIn &fanIn, ArrayRef<SATVarRef> vals, uint32_t numInputs) {
    SATLit negLit = fanIn.neg.getLit();
    for (auto [node, selected] : Range{fanIn.sel}.enumerate()) {
      SATLit selLit = selected.getLit();
      for (auto [row, val] : Range{vals}.enumerate()) {
        SATLit valLit = val.getLit();
        if (node < numInputs) {
          SATLit inLit = bit_select(row, node) ? valLit : -valLit;
          build.buildClauseDef({-selLit, negLit, inLit});
          build.buildClauseDef({-selLit, -negLit, -inLit});
          continue;
        }
        SATLit nodeLit = gates[node - numInputs].rows[row].getLit();
        build.buildClauseDef({-selLit, negLit, -valLit, nodeLit});
        build.buildClauseDef({-selLit, negLit, valLit, -nodeLit});
        build.buildClauseDef({-selLit, -negLit, valLit, nodeLit});
        build.buildClauseDef({-selLit, -negLit, -valLit, -nodeLit});
      }
    }
  }

  void encodeOutput(Gate &gate, uint64_t truth) {
    SmallVec<SATVarRef, 64> matchTruth;
    SmallVec<SATVarRef, 64> matchInverted;
    for (auto [row, val] : Range{gate.rows}.enumerate()) {
      bool bit = bit_select(truth, row);
      matchTruth.push_back(bit ? val : val.negated());
      matchInverted.push_back(bit ? val.negated() : val);
    }
    gate.matchTruth = build.buildGate(OP_AND, matchTruth);
    gate.out = build.buildGate(
        OP_OR, {gate.matchTruth, build.buildGate(OP_AND, matchInverted)});
  }

  void encodeGate(uint32_t numInputs, uint64_t truth) {
    Gate gate;
    SmallVec<SATVarRef, 64> valsA;
    SmallVec<SATVarRef, 64> valsB;
    addVars(gate.a.sel, numInputs + gates.size());
    addVars(gate.b.sel, numInputs + gates.size());
    gate.a.neg = build.buildVar();
    gate.b.neg = build.buildVar();
    addVars(valsA, TruthTable::size(numInputs));
    addVars(valsB, TruthTable::size(numInputs));
    encodeOneHot(gate.a);
    encodeOneHot(gate.b);
    encodeFanIn(gate.a, valsA, numInputs);
    encodeFanIn(gate.b, valsB, numInputs);
    if (config.orderFanIns)
      for (auto [selA, prefixB] : Range{gate.a.sel}.zip(gate.b.prefixCount))
        build.buildClauseDef({-selA.getLit(), -prefixB.getLit()});
    for (auto [valA, valB] : Range{valsA}.zip(valsB))
      gate.rows.push_back(build.buildGate(OP_AND, {valA, valB}));
    encodeOutput(gate, truth);
    gates.push_back(std::move(gate));
  }

  auto prevGates() { return Range{gates}.drop_back(); }

  void encodeAllGatesUsed() {
    SmallVec<SATLit, 32> lits;
    for (Gate &used : prevGates()) {
      lits.clear();
      lits.push_back(-gates.back().out.getLit());
      for (Gate &user : Range{&used + 1, gates.end()}) {
        lits.push_back(user.a.sel[used.getNode()].getLit());
        lits.push_back(user.b.sel[used.getNode()].getLit());
      }
      build.buildClauseDef(lits);
    }
  }

  void encodeNoReapplication(Gate &user) {
    for (Gate &used : prevGates()) {
      SATLit usesGate = user.b.sel[used.getNode()].getLit();
      for (uint32_t node = 0; node < used.getNode(); ++node) {
        SATLit selA = user.a.sel[node].getLit();
        build.buildClauseDef({-usesGate, -selA, -used.a.sel[node].getLit()});
        build.buildClauseDef({-usesGate, -selA, -used.b.sel[node].getLit()});
      }
    }
  }

  void encodeColexOrder(Gate &cur, Gate &next) {
    for (uint32_t hi = 1; hi < cur.getNode(); ++hi) {
      SATLit curB = cur.b.sel[hi].getLit();
      build.buildClauseDef({-curB, -next.b.prefixCount[hi - 1].getLit()});
      for (uint32_t hiA = 1; hiA < hi; ++hiA)
        build.buildClauseDef({-curB, -next.b.sel[hi].getLit(),
                              -cur.a.sel[hiA].getLit(),
                              -next.a.prefixCount[hiA - 1].getLit()});
    }
  }

  SATLit encodeSameFanIn(FanIn &lhs, FanIn &rhs) {
    SATLit same = build.buildVar().getLit();
    for (uint32_t node = 0; node < lhs.sel.size(); ++node)
      build.buildClauseDef(
          {-lhs.sel[node].getLit(), -rhs.sel[node].getLit(), same});
    return same;
  }

  static SATLit invLit(SATVarRef var, bool val) {
    return val ? -var.getLit() : var.getLit();
  }

  void encodeOperatorOrder(Gate &cur, Gate &next, bool onlyDupes) {
    SATLit sameA = encodeSameFanIn(cur.a, next.a);
    SATLit sameB = encodeSameFanIn(cur.b, next.b);
    for (uint32_t curNegs = 0; curNegs < 4; ++curNegs)
      for (uint32_t nextNegs = onlyDupes ? curNegs : 0; nextNegs <= curNegs;
           ++nextNegs)
        build.buildClauseDef({-sameA, -sameB,
                              invLit(cur.a.neg, bit_select(curNegs, 1)),
                              invLit(cur.b.neg, bit_select(curNegs, 0)),
                              invLit(next.a.neg, bit_select(nextNegs, 1)),
                              invLit(next.b.neg, bit_select(nextNegs, 0))});
  }

  void encodeOrderSymmetricInputs(Gate &gate) {
    SmallVec<SATLit, 32> lits;
    for (auto [lo, hi] : symmetricInputs) {
      for (bool hiIsA : {true, false}) {
        lits.clear();
        lits.push_back(-(hiIsA ? gate.a : gate.b).sel[hi].getLit());
        lits.push_back((hiIsA ? gate.b : gate.a).sel[lo].getLit());
        for (Gate &prev : prevGates()) {
          lits.push_back(prev.a.sel[lo].getLit());
          lits.push_back(prev.b.sel[lo].getLit());
        }
        build.buildClauseDef(lits);
      }
    }
  }

  void encodeGates(uint32_t numInputs, uint64_t truth) {
    encodeGate(numInputs, truth);
    Gate &gate = gates.back();
    if (config.allGatesUsed)
      encodeAllGatesUsed();
    if (config.noReapplication)
      encodeNoReapplication(gate);
    if (config.colexOrder && gates.size() > 1)
      encodeColexOrder(gates.end()[-2], gate);
    if (config.colexOperators && gates.size() > 1)
      encodeOperatorOrder(gates.end()[-2], gate, false);
    if (config.orderSymmetricInputs)
      encodeOrderSymmetricInputs(gate);
    if (config.noDupe)
      for (Gate &prev : prevGates())
        encodeOperatorOrder(prev, gate, true);
    build.buildAssume({gate.out});
  }

  LogicBitRef getFanIn(ArrayRef<LogicBitRef> nodes, FanIn &fanIn) {
    auto selected = Range{fanIn.sel}.find_if(
        [&](SATVarRef var) { return solver.value(var); });
    assert(selected != fanIn.sel.end());
    LogicBitRef node = nodes[selected - fanIn.sel.begin()];
    return solver.value(fanIn.neg) ? node.inverted() : node;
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

  void emitLogicGraph(LUTInstrRef lut, ArrayRef<HWValue> ins,
                      TruthTable table) {
    InstrRef top = lut;
    for (InstrRef parent = lut.parentBlock(ctx).defI();
         !parent.is<ModuleIRef>();
         parent = HWInstrRef{parent}.parentBlock(ctx).defI())
      top = parent;
    LogicGraphRef graphRef = ctx.getStore<LogicGraphObj>().create(
        ctx.getCtx<CoreDialectContext>().symbols);
    LogicGraph &graph = graphRef->graph;
    HWInstrBuilder{ctx, top}.buildInstrRaw(LOGIC_GRAPH_DEF, 1).addRef(graphRef);

    HWInstrBuilder hwBuild{ctx, lut};
    SmallVec<LogicBitRef, 16> nodes;
    for (HWValue in : ins) {
      size_t first = Range{ins}.find(in) - ins.begin();
      nodes.push_back(first < nodes.size()
                          ? nodes[first]
                          : buildGraphInput(hwBuild, graphRef, in));
    }
    for (Gate &gate : gates)
      nodes.push_back(
          graph.createAND(getFanIn(nodes, gate.a), getFanIn(nodes, gate.b)));

    LogicBitRef out = graph.getZero();
    bool negated = table == TruthTable::one();
    if (!gates.empty()) {
      out = nodes.back();
      negated = !solver.value(gates.back().matchTruth);
    } else if (auto identity = table.findIdentity(ins.size())) {
      out = nodes[identity->first];
      negated = identity->second;
    }

    WireRef outWire = lut.output();
    lut.def().replace(FatDynObjRef<>{nullref});
    hwBuild.buildInstrRaw(LOGIC_GRAPH_OUTPUT, 3)
        .addRef(outWire)
        .other()
        .addRef(graphRef)
        .addRef(negated ? out.inverted() : out);
    ctx.destroyInstr(lut);
    graphRef.rebuildCaches();
  }

  void synthesizeSAT(LUTInstrRef lut, uint32_t numInputs, TruthTable table) {
    symmetricInputs = table.findSymmetric(numInputs);
    solver.reset();
    build.setInsertIt(lut);
    SATDefIRef satDef = build.buildSATDef();
    BlockRef body = satDef.getBody();
    build.setInsertIt(body);
    bool found = false;
    while (!found) {
      if (gates.size() == config.maxGates)
        report_fatal_error(ctx, lut, "no solution within maxGates");
      InstrRef last = body.getTerminator();
      auto chunk = [&] {
        return Range{last ? std::next(BlockRef::iterator{ctx.getCFG()[last]})
                          : body.begin(),
                     body.end()};
      };
      encodeGates(numInputs, table.raw(numInputs));
      tseitin.lowerRange(chunk());
      for (InstrRef instr : chunk())
        solver.runInstr(instr);
      found = solver.solve() == SATResult::Sat;
    }
    ctx.destroyInstr(satDef);
  }

  TruthTable getTruth(LUTInstrRef lut, uint32_t numInputs) {
    ConstantRef table = lut.truthTable();
    if (!(table.getNumBits() == TruthTable::size(numInputs)))
      report_fatal_error(ctx, lut,
                         "truth table size does not match the input count");
    uint64_t truth = 0;
    for (uint32_t row = 0; row < TruthTable::size(numInputs); ++row) {
      FourState val = table.getBit(row);
      if (val.isUnk())
        report_fatal_error(ctx, lut, "unk truth table bit");
      if (val == FourState::S1)
        truth |= bit_mask<uint64_t>(row);
    }
    return TruthTable(truth).replicate(numInputs);
  }

  void synthesize(LUTInstrRef lut) {
    SmallVec<HWValue, 8> ins{lut.inputs().reverse()};
    if (ins.size() > maxInputs)
      report_fatal_error(ctx, lut, "too many inputs");
    TruthTable table = getTruth(lut, ins.size());
    gates.clear();
    if (!table.isConst() && !table.findIdentity(ins.size()))
      synthesizeSAT(lut, ins.size(), table);
    emitLogicGraph(lut, ins, table);
  }

  void runOnModule(ModuleIRef mod) {
    if (config.noReapplication && !config.orderFanIns)
      report_fatal_error("noReapplication requires orderFanIns");
    if (config.colexOrder && !config.orderFanIns)
      report_fatal_error("colexOrder requires orderFanIns");
    LUTInstrRef lut{nullref};
    for (InstrRef instr : HierBlockRange{mod.block()}) {
      auto asLUT = instr.dyn_as<LUTInstrRef>();
      if (!asLUT)
        continue;
      if (lut)
        report_fatal_error(ctx, asLUT, "only a single hw.LUT allowed");
      lut = asLUT;
    }
    if (lut)
      synthesize(lut);
  }

public:
  void runModule(ModuleIRef mod) { runOnModule(mod); }

  void run() {
    for (auto mod : ctx.getCtx<HWDialectContext>().activeModules())
      runOnModule(mod.iref());
  }

  static constexpr auto runFuncs =
      mk_tuple(&ExactSynthesisPass::run, &ExactSynthesisPass::runModule);

  explicit ExactSynthesisPass(Context &ctx)
      : ctx(ctx), build(ctx), tseitin(ctx), solver(ctx) {}
  auto make(Context &ctx) { return ExactSynthesisPass{ctx}; }
};

} // namespace dyno
