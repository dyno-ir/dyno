#pragma once

#include "dyno/ObjMap.h"
#include "logic/LogicGraph.h"
#include "support/Debug.h"
#include "support/TruthTable.h"
#include <algorithm>
#include <array>
#include <cassert>
#include <iterator>
#include <print>

namespace dyno {

template <std::unsigned_integral Word> class LogicSim {
  LogicGraph &graph;
  RemapObjMap<ObjMapVec<LogicBit, Word>, LogicBitRef::ID_SHIFT> state;

public:
  using word_t = Word;

  LogicSim(LogicGraph &graph) : graph(graph) {
    state.resize(graph.bits().numIDs() >> LogicBitRef::ID_SHIFT);
  }

  static word_t apply(DialectOpcode opc, ArrayRef<word_t> ins) {
    switch (*opc) {
    case *OP_AND: {
      word_t res = ~word_t(0);
      for (word_t in : ins)
        res &= in;
      return res;
    }
    case *OP_XOR: {
      word_t res = 0;
      for (word_t in : ins)
        res ^= in;
      return res;
    }
    case *LOGIC_MUX:
      return (ins[0] & ins[1]) | (~ins[0] & ins[2]);
    case *LOGIC_MAJ:
      return (ins[0] & ins[1]) | (ins[0] & ins[2]) | (ins[1] & ins[2]);
    default:
      dyno_unreachable("unsupported logic graph gate");
    }
  }

  void run() {
    for (InstrRef instr : graph.block())
      runGate(instr.def(0).as<LogicBitRef>());
  }

  word_t runGate(LogicBitRef node) {
    auto def = node.defI();
    std::array<word_t, 3> ins;
    size_t numOps = def.getNumOthers();
    assert(numOps <= ins.size());
    for (size_t i = 0; i < numOps; ++i)
      ins[i] = getState(def.other(i).as<LogicBitRef>());
    word_t res =
        apply(def.getDialectOpcode(), ArrayRef<word_t>{ins.data(), numOps});
    setState(node, res);
    return res;
  }

  word_t getState(LogicBitRef node) {
    if (node.invert())
      return ~getState(node.nonInverted());
    return state[node.nonInverted()];
  }

  void setState(LogicBitRef node, word_t v) {
    assert(!node.invert());
    state[node.nonInverted()] = v;
  }

  void resetIO() {
    state.clear();
    state.resize(graph.bits().numIDs() >> LogicBitRef::ID_SHIFT);
  }
  void setInput(unsigned i, word_t val) { setState(graph.inputs[i].bit, val); }
  word_t getInput(unsigned i) { return getState(graph.inputs[i].bit); }
  word_t getOutput(unsigned i) { return getState(graph.outputs[i].bit); }

  static bool lec(LogicGraph &a, LogicGraph &b) {
    unsigned numInputs = a.inputs.size();
    unsigned otherNumInputs = b.inputs.size();
    if (numInputs != otherNumInputs || a.outputs.size() != b.outputs.size()) {
      DYNO_DBG(dbgs() << "[LEC] Incompatible logic graph");
      return false;
    }
    unsigned numOutputs = a.outputs.size();
    if (numInputs == 0 || numOutputs == 0)
      return true;

    LogicSim aSim(a);
    LogicSim bSim(b);

    aSim.resetIO();
    bSim.resetIO();

    auto &planes = tt_increment_planes<word_t>;
    unsigned numStaticInputs = std::min(unsigned(planes.size()), numInputs);
    for (unsigned i = 0; i < numStaticInputs; ++i) {
      word_t in = planes[i];
      aSim.setInput(i, in);
      bSim.setInput(i, in);
    }

    while (true) {
      aSim.run();
      bSim.run();
      // Check for output mismatches
      for (unsigned i = 0; i < numOutputs; ++i) {
        word_t aV = aSim.getOutput(i);
        word_t bV = bSim.getOutput(i);
        if (aV != bV) {
          DYNO_DBG(
              std::print(dbgs(), "[LEC] Mismatch: {} ({:x}, {:x})", i, aV, bV));
          return false;
        }
      }
      // Increment inputs
      unsigned i = numStaticInputs;
      for (; i < numInputs; ++i) {
        word_t v = aSim.getInput(i);
        bool isSet = bool(v);
        word_t invertedV = ~v;
        aSim.setInput(i, invertedV);
        bSim.setInput(i, invertedV);
        if (!isSet)
          break;
      }
      // Toggled all inputs back to 0 -> done!
      if (i == numInputs)
        return true;
    }
  }
};
} // namespace dyno
