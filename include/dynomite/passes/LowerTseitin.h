#pragma once

#include "dyno/DestroyMap.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "dynomite/DMTBuilder.h"
#include "dynomite/DMTInstr.h"
#include "logic/LogicGraph.h"
#include "support/Bits.h"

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
      encodeAND(gate, ops);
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
    bool isOR = gateInstr.isOpc(OP_OR);
    bool negateIns = gateInstr.isOpc(OP_OR, OP_NOT);
    ops.clear();
    for (SATVarRef var : gateInstr.others().as<SATVarRef>())
      ops.push_back(negateIns ? -var.getLit() : var.getLit());
    SATLit gate = build.buildMovedVarDef(gateInstr.def(0)).getLit();
    if (gateInstr.isOpc(OP_XOR))
      encodeXOR(gate, ops);
    else
      encodeAND(isOR ? -gate : gate, ops);
  }

public:
  void run() {
    destroyMap.clear();
    destroyMap.resize(ctx.getStore<Instr>().numIDs());
    for (InstrRef instr : ctx.getCtx<DMTDialectContext>().problems) {
      auto satDef = instr.dyn_as<SATDefIRef>();
      if (!satDef)
        continue;
      for (InstrRef bodyInstr : satDef.getBody()) {
        if (!bodyInstr.isOpc(OP_AND, OP_OR, OP_XOR, OP_NOT, LOGIC_GRAPH_DEF))
          continue;
        build.setInsertIt(bodyInstr);
        if (bodyInstr.isOpc(LOGIC_GRAPH_DEF))
          lowerGraph(bodyInstr);
        else
          lowerGate(bodyInstr);
        destroyMap.mark(bodyInstr);
      }
    }
    destroyMap.apply(ctx.getStore<Instr>(),
                     [&](InstrRef instr) { ctx.destroyInstr(instr); });
  }

  static constexpr auto runFuncs = mk_tuple(&LowerTseitinPass::run);

  explicit LowerTseitinPass(Context &ctx) : ctx(ctx), build(ctx) {}
  auto make(Context &ctx) { return LowerTseitinPass{ctx}; }
};

} // namespace dyno
