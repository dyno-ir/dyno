#include "logic/AIGCut.h"
#include "logic/AIGPrinter.h"
#include "logic/passes/AIGBalance.h"
#include "logic/passes/AIGSim.h"
#include "logic/LogicGraph.h"
#include <cassert>
#include <fstream>

using namespace dyno;

int main() {
  std::ofstream os{"dump-logic.dot"};
  AIGDotPrinter aigPrinter(os);
  LogicGraph aig;

  SmallVec<LogicBitRef, 8> ins;
  for (unsigned i = 0; i < 10; ++i)
    ins.emplace_back(aig.createInput());

  auto out1 = aig.createAND(aig.createAND(ins[0], ins[1]), ins[2]);
  aig.createOutput(out1);

  auto out2 = aig.createAND(aig.createAND(ins[0], ins[1]).inverted(), ins[2]);
  aig.createOutput(out2);

  aigPrinter.print(aig);

  AIGBalance bal{aig};
  LogicGraph newAIG = bal.run();
  assert(AIGSim<uint64_t>::lec(aig, newAIG));

  aigPrinter.print(newAIG);

  AIGCutGenerator aigCuts{newAIG};
  aigCuts.run();
}
