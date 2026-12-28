#pragma once

#include "dyno/ObjMap.h"
#include "logic/LogicGraph.h"
#include "support/Debug.h"
#include "support/TempBind.h"
#include <algorithm>
#include <cassert>

namespace dyno {

class AIGNodeRemap {
  RemapObjMap<ObjMapVec<LogicBit, LogicBitRef>, LogicBitRef::ID_SHIFT> map;

public:
  void clear() { map.clear(); }
  void resize(size_t sz) { map.resize(sz, nullref); }
  void insert(LogicBitRef old, LogicBitRef newBit) {
    map.get_ensure(old.nonInverted()) = newBit;
  }
  LogicBitRef operator[](LogicBitRef old) {
    auto bit = map[old.nonInverted()];
    if (!bit)
      return nullref;
    return old.invert() ? bit.inverted() : bit;
  }
};

class AIGBalance {
public:
  struct Config {
    unsigned maxUseCount = 2;
  };
  Config config;

  SmallVec<LogicBitRef, 8> findMulti(LogicBitRef root) {
    assert(root.isGate());
    SmallVec<LogicBitRef, 8> dfs;
    SmallVec<LogicBitRef, 8> multi;
    auto handleNode = [&](LogicBitRef node) {
      if (node.invert() || node.isTerminator() ||
          aig.getUseCount(node) > config.maxUseCount)
        multi.push_back(node);
      else
        dfs.push_back(node);
    };
    root.defI().others().as<LogicBitRef>().for_each(handleNode);
    while (!dfs.empty()) {
      auto node = dfs.pop_back_val();
      node.defI().others().as<LogicBitRef>().for_each(handleNode);
    }
    return multi;
  }

  LogicBitRef createNew(LogicBitRef old, LogicBitRef lhs, LogicBitRef rhs) {
    auto node = newAig->createAND(lhs, rhs);
    remap.insert(old, node);
    height.get_ensure(node.nonInverted()) =
        1 + std::max(height[lhs.nonInverted()], height[rhs.nonInverted()]);
    return node;
  }

  void rebalanceMulti(LogicBitRef root, SmallVecImpl<LogicBitRef> &multi) {
    assert(!multi.empty());
    if (multi.size() == 1) {
      remap.insert(root, multi[0]);
      return;
    }
    if (multi.size() == 2) {
      createNew(root, remap[multi[0]], remap[multi[1]]);
      return;
    }
    for (auto &nodeRef : multi)
      nodeRef = remap[nodeRef];
    auto comp = [&](LogicBitRef l, LogicBitRef r) {
      return height[l.nonInverted()] > height[r.nonInverted()];
    };
    std::make_heap(multi.begin(), multi.end(), comp);
    while (true) {
      std::pop_heap(multi.begin(), multi.end(), comp);
      auto lhs = multi.pop_back_val();
      if (multi.empty())
        return;
      std::pop_heap(multi.begin(), multi.end(), comp);
      auto rhs = multi.pop_back_val();
      multi.push_back(createNew(root, lhs, rhs));
      std::push_heap(multi.begin(), multi.end(), comp);
    }
  }

  void balanceImpl(LogicBitRef root) {
    if (root.isTerminator() || remap[root])
      return;
    auto multi = findMulti(root);
    DYNO_DBGV(dbgs() << "[Balance] Multigate " << Range{multi});
    aig.normalizeGate(OP_AND, multi);
    aig.simplifyGate(OP_AND, multi);
    DYNO_DBGV(dbgs() << " simplified to " << Range{multi} << '\n');
    for (auto node : multi)
      balanceImpl(node);
    rebalanceMulti(root, multi);
  }

  LogicGraph run() {
    LogicGraph graph{aig.core.symbols};
    auto tok = newAig.bind(&graph);
    remap.clear();
    remap.resize(aig.bits().numIDs() >> LogicBitRef::ID_SHIFT);
    height.clear();
    remap.insert(aig.getZero(), graph.getZero());
    height.get_ensure(graph.getZero().nonInverted()) = 0;
    for (auto oldInput : aig.inputs) {
      auto newInput = graph.createInput();
      remap.insert(oldInput.bit, newInput);
      height.get_ensure(newInput.nonInverted()) = 0;
    }
    for (auto out : aig.outputs) {
      balanceImpl(out.bit.nonInverted());
      graph.createOutput(remap[out.bit]);
    }
    return graph;
  }

  LogicGraph &aig;
  TempBindPtr<LogicGraph> newAig;
  AIGNodeRemap remap;
  RemapObjMap<ObjMapVec<LogicBit, uint32_t>, LogicBitRef::ID_SHIFT> height;

  AIGBalance(LogicGraph &aig) : aig(aig) {}
};

} // namespace dyno
