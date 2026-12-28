#pragma once

#include "dyno/DestroyMap.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "dynomite/DMTBuilder.h"
#include "dynomite/DMTInstr.h"
#include "logic/LogicGraph.h"
#include "support/Bits.h"
#include "support/Utility.h"

namespace dyno {

class LowerTseitinPass : public Pass<LowerTseitinPass> {
  Context &ctx;
  DMTBuilder build;
  SmallVec<SATLit, 16> lits;
  SmallVec<SATLit, 16> ops;
  static constexpr size_t xorCut = 4;
  DestroyMap<Instr> destroyMap;
  RemapObjMap<ObjMapVec<LogicBit, SATLit>, LogicBitRef::ID_SHIFT> nodeLits;

  void encodeAND(SATLit gate, ArrayRef<SATLit> ins) {
    lits.clear();
    lits.push_back(gate);
    for (SATLit in : ins) {
      build.buildClauseDef({-gate, in});
      lits.push_back(-in);
    }
    build.buildClauseDef(lits);
  }

  void encodeXORDirect(SATLit gate, ArrayRef<SATLit> ins) {
    for (uint32_t mask = 0; mask < bit_mask<uint32_t>(ins.size()); ++mask) {
      lits.clear();
      lits.push_back(std::popcount(mask) % 2 ? gate : -gate);
      for (size_t i = 0; i < ins.size(); ++i)
        lits.push_back(mask & bit_mask<uint32_t>(i) ? -ins[i] : ins[i]);
      build.buildClauseDef(lits);
    }
  }

  void encodeXOR(SATLit gate, ArrayRef<SATLit> ins) {
    SmallVec<SATLit, xorCut> xorChunk;
    for (SATLit in : ins) {
      if (xorChunk.size() == xorCut) {
        SATLit part = build.buildVar().getLit();
        encodeXORDirect(part, xorChunk);
        xorChunk.clear();
        xorChunk.push_back(part);
      }
      xorChunk.push_back(in);
    }
    encodeXORDirect(gate, xorChunk);
  }

  SATLit buildAND(ArrayRef<SATLit> ins) {
    if (ins.size() == 1)
      return ins.front();
    SATLit gate = build.buildVar().getLit();
    encodeAND(gate, ins);
    return gate;
  }

  void encodeMAJ(SATLit gate, ArrayRef<SATLit> ins) {
    for (uint32_t skip = 0; skip < 3; ++skip) {
      SATLit lhs = ins[(skip + 1) % 3];
      SATLit rhs = ins[(skip + 2) % 3];
      build.buildClauseDef({-lhs, -rhs, gate});
      build.buildClauseDef({lhs, rhs, -gate});
    }
  }

  void encodeMUX(SATLit gate, ArrayRef<SATLit> ins) {
    SATLit sel = ins[0];
    build.buildClauseDef({-sel, -ins[1], gate});
    build.buildClauseDef({-sel, ins[1], -gate});
    build.buildClauseDef({sel, -ins[2], gate});
    build.buildClauseDef({sel, ins[2], -gate});
    build.buildClauseDef({-ins[1], -ins[2], gate});
    build.buildClauseDef({ins[1], ins[2], -gate});
  }

  SATLit getNodeLit(LogicBitRef bit) {
    SATLit lit = nodeLits[bit];
    return bit.invert() ? -lit : lit;
  }

  void lowerGraph(InstrRef graphDef) {
    auto graphRef = graphDef.def(0).as<LogicGraphRef>();
    LogicGraph &graph = graphRef->graph;
    nodeLits.clear();
    SATLit zero = build.buildVar().getLit();
    nodeLits.get_ensure(graph.getZero()) = zero;
    build.buildClauseDef({-zero});

    for (auto use : graphRef.uses()) {
      InstrRef io = use.instr();
      if (!io.isOpc(LOGIC_GRAPH_INPUT))
        continue;
      for (unsigned i = 0; i < io.getNumDefs(); ++i)
        nodeLits.get_ensure(io.def(i).as<LogicBitRef>()) =
            io.other(i).as<SATVarRef>().getLit();
    }

    for (InstrRef instr : graph.block()) {
      ops.clear();
      for (auto op : instr.others())
        ops.push_back(getNodeLit(op.as<LogicBitRef>()));
      SATLit gate = build.buildVar().getLit();
      nodeLits.get_ensure(instr.def(0).as<LogicBitRef>()) = gate;
      switch (*instr.getDialectOpcode()) {
      case *OP_AND:
        encodeAND(gate, ops);
        break;
      case *OP_XOR:
        encodeXOR(gate, ops);
        break;
      case *LOGIC_MAJ:
        encodeMAJ(gate, ops);
        break;
      case *LOGIC_MUX:
        encodeMUX(gate, ops);
        break;
      default:
        dyno_unreachable("unsupported logic graph gate");
      }
    }

    while (graphRef.getNumUses()) {
      InstrRef io = (*graphRef.use_begin()).instr();
      build.setInsertIt(io);
      if (io.isOpc(LOGIC_GRAPH_OUTPUT))
        for (unsigned i = 0; i < io.getNumDefs(); ++i)
          encodeAND(build.buildMovedVarDef(io.def(i)).getLit(),
                    {getNodeLit(io.other(i + 1).as<LogicBitRef>())});
      for (OperandRef op : io)
        op.replace(FatDynObjRef<>{nullref});
      destroyMap.mark(io);
    }
  }

  void lowerGate(InstrRef gateInstr) {
    bool negateIns = gateInstr.isOpc(OP_OR, OP_NOT);
    ops.clear();
    for (SATVarRef var : gateInstr.others().as<SATVarRef>())
      ops.push_back(negateIns ? -var.getLit() : var.getLit());
    SATLit gate = build.buildMovedVarDef(gateInstr.def(0)).getLit();
    switch (*gateInstr.getDialectOpcode()) {
    case *OP_XOR:
    case *OP_ICMP_NE:
      encodeXOR(gate, ops);
      return;
    case *OP_ICMP_EQ:
      encodeXOR(-gate, ops);
      return;
    case *OP_OR:
      encodeAND(-gate, ops);
      return;
    case *OP_AND:
    case *OP_NOT:
      encodeAND(gate, ops);
      return;
    }
    dyno_unreachable("not a gate");
  }

  void lowerImplies(SATImpliesIRef implies) {
    SATLit lhs = implies.getLHS().getLit();
    SATLit rhs = implies.getRHS().getLit();
    SATLit gate = build.buildMovedVarDef(implies.result()).getLit();
    encodeAND(-gate, {lhs, -rhs});
  }

  void lowerUnaryCounter(SATUnaryCounterIRef counter) {
    SATLit prev = build.buildMovedVarDef(counter.atLeast(1)).getLit();
    for (uint32_t count = 2; count <= counter.getMaxCount(); ++count) {
      SATLit cur = build.buildMovedVarDef(counter.atLeast(count)).getLit();
      build.buildClauseDef({-cur, prev});
      prev = cur;
    }
  }

  void lowerSeqCounter(SATSeqCounterIRef counter) {
    uint32_t numIns = counter.getNumIns();
    SmallVec<SATLit, 32> outs;
    for (OperandRef def : counter.defs())
      outs.push_back(build.buildMovedVarDef(def).getLit());
    for (auto [prefix, in] : Range{counter.getIns()}.enumerate()) {
      for (uint32_t level = 0; level < counter.getMaxCount(); ++level) {
        SATLit out = outs[level * numIns + prefix];
        if (level > prefix) {
          build.buildClauseDef({-out});
          continue;
        }
        ops.clear();
        if (level)
          ops.push_back(outs[(level - 1) * numIns + prefix - 1]);
        ops.push_back(in.getLit());
        if (level == prefix)
          encodeAND(out, ops);
        else
          encodeAND(-out, {-outs[level * numIns + prefix - 1], -buildAND(ops)});
      }
    }
  }

  void lowerCardinality(SATCardinalityIRef card) {
    uint32_t count = card.getCount();
    SmallVec<SATVarRef, 16> ins{card.getIns()};
    SATLit gate = build.buildMovedVarDef(card.result()).getLit();
    if (count > ins.size()) {
      build.buildClauseDef({-gate});
      return;
    }
    SATSeqCounterIRef counter =
        build.buildSeqCounter(std::min(count + 1, ins.size()), ins);
    SmallVec<SATLit, 2> exact;
    if (count)
      exact.push_back(counter.getAtLeast(count, ins.size()).getLit());
    if (count < ins.size())
      exact.push_back(-counter.getAtLeast(count + 1, ins.size()).getLit());
    lowerSeqCounter(counter);
    ctx.destroyInstr(counter);
    encodeAND(gate, exact);
  }

public:
  void lowerRange(Range<BlockRef::iterator> instrs) {
    destroyMap.clear();
    destroyMap.resize(ctx.getStore<Instr>().numIDs());
    for (InstrRef bodyInstr : instrs) {
      build.setInsertIt(bodyInstr);
      switch (*bodyInstr.getDialectOpcode()) {
      case *OP_AND:
      case *OP_OR:
      case *OP_XOR:
      case *OP_NOT:
      case *OP_ICMP_EQ:
      case *OP_ICMP_NE:
        lowerGate(bodyInstr);
        break;
      case *DMT_IMPLIES:
        lowerImplies(bodyInstr);
        break;
      case *DMT_CARDINALITY:
        lowerCardinality(bodyInstr);
        break;
      case *DMT_SEQ_COUNTER:
        lowerSeqCounter(bodyInstr);
        break;
      case *DMT_UNARY_COUNTER:
        lowerUnaryCounter(bodyInstr);
        break;
      case *LOGIC_GRAPH_DEF:
        lowerGraph(bodyInstr);
        break;
      default:
        continue;
      }
      destroyMap.mark(bodyInstr);
    }
    destroyMap.apply(ctx.getStore<Instr>(),
                     [&](InstrRef instr) { ctx.destroyInstr(instr); });
  }

  void run() {
    for (InstrRef instr : ctx.getCtx<DMTDialectContext>().problems)
      if (auto satDef = instr.dyn_as<SATDefIRef>())
        lowerRange(Range{satDef.getBody().begin(), satDef.getBody().end()});
  }

  static constexpr auto runFuncs = mk_tuple(&LowerTseitinPass::run);

  explicit LowerTseitinPass(Context &ctx) : ctx(ctx), build(ctx) {}
  auto make(Context &ctx) { return LowerTseitinPass{ctx}; }
};

} // namespace dyno
