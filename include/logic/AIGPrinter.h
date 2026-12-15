#pragma once

#include "logic/LogicGraph.h"
#include "support/ErrorRecovery.h"
#include <format>
#include <functional>
#include <ostream>

namespace dyno {

class AIGDotPrinter {
  std::ostream &os;

  std::string formatName(LogicBitRef node) {
    if (!node)
      return "null";
    return std::format("{}", node.idx());
  }

  void dumpEdge(LogicBitRef a, LogicBitRef b) {
    std::print(os, "{} -> {}{}\n", formatName(a), formatName(b),
               a.invert() ? "[style=dotted]" : "");
  }

public:
  void print(LogicGraph &aig,
             std::function<void(std::ostream &os, LogicBitRef)> labelFunc = nullptr) {
    os << "digraph logic {\n";
    os << "rankdir=LR\n";
    os << "node [shape=box]\n";
    for (auto instr : aig.instrs()) {
      if (!instr.isOpc(OP_AND))
        report_fatal_error("unsupported logic graph opcode");
      auto node = instr.def(0).as<LogicBitRef>();
      os << formatName(node);
      if (labelFunc) {
        os << " [label=\"";
        labelFunc(os, node);
        os << "\"]";
      }
      os << "\n";
    }
    os << "node [shape=doublecircle]\n";
    for (auto instr : aig.instrs()) {
      if (!instr.isOpc(OP_AND))
        report_fatal_error("unsupported logic graph opcode");
      auto node = instr.def(0).as<LogicBitRef>();
      auto defI = node.defI();
      dumpEdge(defI.other(0).as<LogicBitRef>(), node);
      dumpEdge(defI.other(1).as<LogicBitRef>(), node);
    }
    for (auto [out, op] : aig.outputs)
      dumpEdge(out, out);
    os << "}\n";
  }

  explicit AIGDotPrinter(std::ostream &os) : os(os) {}
};

} // namespace dyno
