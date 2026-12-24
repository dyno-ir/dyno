#pragma once

#include "logic/LogicGraph.h"
#include "support/Debug.h"
#include "dyno/ObjMap.h"
#include "support/TruthTable.h"
#include <algorithm>
#include <cassert>
#include <iterator>
#include <print>

namespace dyno {

template <std::unsigned_integral Word> class AIGSim {
  LogicGraphRef aigRef;
  RemapObjMap<ObjMapVec<LogicBit, Word>, LogicBitRef::ID_SHIFT> state;

public:
  using word_t = Word;

  AIGSim(LogicGraphRef aigRef) : aigRef(aigRef) {
    state.resize(aigRef->graph.bits().numIDs() >> LogicBitRef::ID_SHIFT);
  }

  void run() {
    for (auto node : aigRef->graph.gates())
      runGate(node);
  }

  word_t runGate(LogicBitRef node) {
    assert(node.isGate());
    auto def = node.defI();
    word_t res = ~word_t{0};
    for (auto op : def.others())
      res &= getState(op.as<LogicBitRef>());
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
    state.resize(aigRef->graph.bits().numIDs() >> LogicBitRef::ID_SHIFT);
  }
  void setInput(unsigned i, word_t val) {
    setState(aigRef->graph.inputs[i].bit, val);
  }
  word_t getInput(unsigned i) {
    return getState(aigRef->graph.inputs[i].bit);
  }

  static bool lec(LogicGraphRef a, LogicGraphRef b) {
    unsigned numInputs = a->graph.inputs.size();
    unsigned otherNumInputs = b->graph.inputs.size();
    unsigned numOutputs = a.outputCount();
    if (numInputs != otherNumInputs || numOutputs != b.outputCount()) {
      DYNO_DBG(dbgs() << "[LEC] Incompatible AIG");
      return false;
    }
    if (numInputs == 0 || numOutputs == 0)
      return true;

    AIGSim aSim(a);
    AIGSim bSim(b);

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
      for (auto [i, aOut, bOut] :
           a.outputBits().zip(b.outputBits()).enumerate().flat()) {
        word_t aV = aSim.getState(aOut);
        word_t bV = bSim.getState(bOut);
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
