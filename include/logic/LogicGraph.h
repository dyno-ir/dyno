#pragma once

#include "dyno/Constant.h"
#include "dyno/Context.h"
#include "dyno/Instr.h"
#include "dyno/InstrMixin.h"
#include "dyno/NewDeleteObjStore.h"
#include "dyno/Obj.h"
#include "dyno/ObjMap.h"
#include "dyno/Symbol.h"
#include "hw/Wire.h"
#include "hw/passes/CommonSubexpressionElimination.h"
#include "logic/IDs.h"
#include "op/IDs.h"
#include "op/OpContext.h"
#include "support/ArrayRef.h"
#include "support/Bits.h"
#include "support/Ranges.h"
#include "type/TypeInfo.h"
#include <algorithm>
#include <cassert>
#include <ostream>
#include <utility>

namespace dyno {

class LogicBit {
public:
  InstrDefUse defUse;
  LogicBit(DynObjRef) {}
  LogicBit(DynObjRef, FatObjRef<LogicBit>) {}
};

class LogicBitRef : public FatObjRef<LogicBit>,
                    public InstrDefUseMixin<LogicBitRef> {
public:
  using FatObjRef<LogicBit>::FatObjRef;
  LogicBitRef() = default;
  LogicBitRef(nullref_t) : FatObjRef<LogicBit>(nullref) {}
  LogicBitRef(DynObjRef ref, LogicBit *ptr)
      : FatObjRef<LogicBit>(ObjID(ref.getObjID()), ptr, 0) {}
  LogicBitRef(FatDynObjRef<> ref)
      : FatObjRef<LogicBit>(ObjID(ref.getObjID()), ref.getPtr(), 0) {}

  static constexpr uint32_t ID_SHIFT = 1;
  static constexpr uint32_t ID_MASK = bit_mask_ones<uint32_t>(ID_SHIFT);

  static bool is_impl(const DynObjRef &ref) {
    return ref.getType() == DialectType{DIALECT_LOGIC, LOGIC_BIT.type};
  }

  bool invert() const { return (getObjID().num & ID_MASK) != 0; }
  uint32_t idx() const { return getObjID().num >> ID_SHIFT; }

  LogicBitRef inverted() const {
    return LogicBitRef{DynObjRef{DIALECT_LOGIC, LOGIC_BIT.type,
                                 ObjID(getObjID().num ^ ID_MASK), 0},
                       getPtr()};
  }
  LogicBitRef nonInverted() const {
    return LogicBitRef{DynObjRef{DIALECT_LOGIC, LOGIC_BIT.type,
                                 ObjID(getObjID().num & ~ID_MASK), 0},
                       getPtr()};
  }

  InstrRef defI() const { return (*this)->defUse.getDef().instr(); }

  bool isGate() const {
    return (*this)->defUse.hasSingleDef() && defI().isOpc(OP_AND);
  }
  bool isTerminator() const { return !(*this)->defUse.hasSingleDef(); }

  friend bool operator==(LogicBitRef lhs, LogicBitRef rhs) {
    return static_cast<const DynObjRef &>(lhs) ==
           static_cast<const DynObjRef &>(rhs);
  }
  friend bool operator!=(LogicBitRef lhs, LogicBitRef rhs) {
    return !(lhs == rhs);
  }
  friend bool operator<(LogicBitRef lhs, LogicBitRef rhs) {
    return lhs.getObjID().num < rhs.getObjID().num;
  }
  friend std::ostream &operator<<(std::ostream &os, LogicBitRef ref) {
    if (!ref)
      return os << "nullref";
    if (ref.invert())
      os << "inv(";
    os << "bit[" << ref.idx() << "]";
    if (ref.invert())
      os << ")";
    return os;
  }
};

template <> struct ObjTraits<LogicBit> {
  using FatRefT = LogicBitRef;
  static constexpr DialectType ty{LOGIC_BIT};
};

class LogicBitStore {
  RemapStore<NewDeleteObjStore<LogicBit>, LogicBitRef::ID_SHIFT, 0> store;

public:
  using value_type = LogicBit;
  using FatRefT = LogicBitRef;
  static constexpr DialectType ty{LOGIC_BIT};

  LogicBitRef create() { return store.create(); }
  LogicBitRef create(FatObjRef<LogicBit> &&) { return create(); }

  LogicBitRef resolve(ObjRef<LogicBit> ref) {
    bool invert = ref.getObjID().num & LogicBitRef::ID_MASK;
    auto baseRef = store.resolve(
        ObjRef<LogicBit>{ObjID(ref.getObjID().num & ~LogicBitRef::ID_MASK)});
    return invert ? baseRef.inverted() : baseRef;
  }

  void destroy(LogicBitRef ref) { store.destroy(ref.nonInverted()); }

  ObjID::num_t numIDs() { return store.numIDs(); }

  auto objs() { return store.objs(); }
  auto begin() { return objs().begin(); }
  auto end() { return objs().end(); }
  void reset() { store.reset(); }
};

class LogicGraphContext : public ContextMixin<LogicGraphContext> {
public:
  Tuple<LogicBitStore> stores;
  static constexpr DialectID dialect{DIALECT_LOGIC};

  template <typename T> auto &getStore();
  template <> auto &getStore<LogicBit>() { return stores.get<0>(); }
};

struct LogicIO {
  LogicBitRef bit;
  OperandRef operand;
};

class LogicGraph {
public:
  CoreDialectContext core;
  OpDialectContext op;
  LogicGraphContext logic;
  Context ctx;
  BlockRef blockRef;
  Vec<LogicIO> inputs;
  Vec<LogicIO> outputs;
  LogicBitRef zero;
  RemapObjMap<ObjMapVec<LogicBit, unsigned>, LogicBitRef::ID_SHIFT> useCounts;
  RemapObjMap<ObjMapVec<LogicBit, unsigned>, LogicBitRef::ID_SHIFT> heights;
  CSEDedupeMap dedupeMap;

  LogicGraph(SymbolStore *symbols = nullptr) : core(symbols), dedupeMap(ctx) {
    ctx.registerDialect(core);
    ctx.registerDialect(op);
    ctx.registerDialect(logic);
    instrs().destroyHooks.emplace_back(
        [this](InstrRef instr) { dedupeMap.erase(instr); });
    blockRef = core.createBlock();
    zero = createBit();
    assert(zero.idx() == 0);
    assert(getOne().idx() == 0 && getOne().invert());
  }

  LogicGraph(const LogicGraph &other)
      : core(other.core.symbols), dedupeMap(ctx) {
    ctx.registerDialect(core);
    ctx.registerDialect(op);
    ctx.registerDialect(logic);
    instrs().destroyHooks.emplace_back(
        [this](InstrRef instr) { dedupeMap.erase(instr); });

    auto &o = const_cast<LogicGraph &>(other);
    blockRef = core.createBlock();
    zero = createBit();
    assert(zero.idx() == 0);

    Vec<LogicBitRef> bitMap;
    bitMap.resize(o.bits().numIDs() >> LogicBitRef::ID_SHIFT,
                  LogicBitRef{nullref});
    bitMap[0] = zero;
    for (auto oldBit : o.bits()) {
      auto idx = oldBit.idx();
      auto newBit = idx == 0 ? zero : createBit();
      bitMap[idx] = newBit;
    }

    auto mapRef = [&](LogicBitRef old) {
      auto bit = bitMap[old.idx()];
      return old.invert() ? bit.inverted() : bit;
    };

    for (auto oldInstr : o.block()) {
      auto newInstr = ctx.getStore<Instr>().create(oldInstr.getNumOperands(),
                                                   oldInstr.getDialectOpcode());
      InstrBuilder ib{newInstr};
      for (auto oldDef : oldInstr.defs())
        ib.addRef(mapRef(oldDef.as<LogicBitRef>()));
      ib.other();
      for (auto oldOp : oldInstr.others())
        ib.addRef(mapRef(oldOp.as<LogicBitRef>()));
      blockRef.append(newInstr);
      dedupeMap.findOrInsert(newInstr);
    }

    for (auto oldIn : o.inputs)
      inputs.emplace_back(LogicIO{mapRef(oldIn.bit), oldIn.operand});
    for (auto oldOut : o.outputs)
      outputs.emplace_back(LogicIO{mapRef(oldOut.bit), oldOut.operand});
    rebuildUseCounts();
    rebuildHeights();
  }

  LogicGraph &operator=(const LogicGraph &) = delete;

  InstrStore &instrs() { return ctx.getStore<Instr>(); }
  BlockRef block() { return blockRef; }
  LogicBitStore &bits() {
    return ctx.getCtx<LogicGraphContext>().getStore<LogicBit>();
  }

  LogicBitRef createBit() {
    auto bit = bits().create();
    useCounts.ensure(bit);
    heights.ensure(bit);
    return bit;
  }

  LogicBitRef getZero() {
    if (!zero) {
      zero = createBit();
      assert(zero.idx() == 0);
    }
    return zero;
  }
  LogicBitRef getOne() { return getZero().inverted(); }

  LogicBitRef createGateRaw(DialectOpcode opc, ArrayRef<LogicBitRef> operands) {
    auto bit = createBit();
    auto instr = instrs().create(1 + operands.size(), opc);
    {
      InstrBuilder ib{instr};
      ib.addRef(bit);
      ib.other();
      ib.addRefs(Range{operands});
    }

    auto [found, it] = dedupeMap.findOrInsert(instr);
    if (found) {
      auto existing = ctx.getStore<Instr>().resolve(it.val());
      ctx.destroyInstr(instr);
      return existing.def(0).as<LogicBitRef>();
    }

    blockRef.append(instr);
    unsigned height = 0;
    for (auto op : operands) {
      ++useCounts[op.nonInverted()];
      height = std::max(height, getHeight(op));
    }
    heights[bit] = height + 1;
    return bit;
  }

  static OperandRef nullOperand() { return OperandRef{InstrRef{nullref}, 0}; }

  LogicBitRef createInput() {
    auto bit = createBit();
    inputs.emplace_back(LogicIO{bit, nullOperand()});
    return bit;
  }

  LogicBitRef createOutput(LogicBitRef bit) {
    outputs.emplace_back(LogicIO{bit, nullOperand()});
    ++useCounts[bit.nonInverted()];
    return bit;
  }

  auto gates() {
    return Range{block()}
        .filter([](InstrRef instr) { return instr.isOpc(OP_AND); })
        .transform([](size_t, InstrRef instr) {
          return instr.def(0).as<LogicBitRef>();
        });
  }

  unsigned getUseCount(LogicBitRef ref) { return useCounts[ref.nonInverted()]; }
  unsigned getHeight(LogicBitRef ref) { return heights[ref.nonInverted()]; }

  LogicBitRef simplifyAND(LogicBitRef lhs, LogicBitRef rhs) {
    if (lhs == rhs)
      return lhs;
    if (lhs == rhs.inverted())
      return getZero();
    if (lhs == getZero() || rhs == getZero())
      return getZero();
    if (lhs == getOne())
      return rhs;
    if (rhs == getOne())
      return lhs;
    return nullref;
  }

  bool normalizeGate(DialectOpcode opc, MutArrayRef<LogicBitRef> ops) {
    bool inverted = false;
    switch (*opc) {
    case *OP_AND:
      break;
    case *OP_XOR:
      for (LogicBitRef &op : ops) {
        inverted ^= op.invert();
        op = op.nonInverted();
      }
      break;
    case *LOGIC_MAJ:
      inverted = ops[0].invert() + ops[1].invert() + ops[2].invert() >= 2;
      if (inverted)
        for (LogicBitRef &op : ops)
          op = op.inverted();
      break;
    case *LOGIC_MUX:
      if (ops[0].invert()) {
        ops[0] = ops[0].inverted();
        std::swap(ops[1], ops[2]);
      }
      inverted = ops[1].invert();
      if (inverted) {
        ops[1] = ops[1].inverted();
        ops[2] = ops[2].inverted();
      }
      return inverted;
    default:
      dyno_unreachable("unsupported logic graph gate");
    }
    std::sort(ops.begin(), ops.end());
    return inverted;
  }

  void simplifyGate(DialectOpcode opc, SmallVecImpl<LogicBitRef> &ops) {
    switch (*opc) {
    case *OP_AND: {
      unsigned iOut = 0;
      for (LogicBitRef op : ops) {
        if (op == getOne())
          continue;
        LogicBitRef simple = iOut ? simplifyAND(ops[iOut - 1], op) : nullref;
        if (simple)
          ops[iOut - 1] = simple;
        else
          ops[iOut++] = op;
      }
      ops.downsize(iOut);
      if (ops.empty())
        ops.push_back(getOne());
      return;
    }
    case *OP_XOR: {
      unsigned iOut = 0;
      for (LogicBitRef op : ops) {
        if (op == getZero())
          continue;
        if (iOut && ops[iOut - 1] == op)
          --iOut;
        else
          ops[iOut++] = op;
      }
      ops.downsize(iOut);
      if (ops.empty())
        ops.push_back(getZero());
      return;
    }
    case *LOGIC_MAJ:
      if (ops[0] == ops[1] || ops[1] == ops[2])
        ops[0] = ops[1];
      else if (ops[0] == ops[1].inverted())
        ops[0] = ops[2];
      else if (ops[1] != ops[2].inverted())
        return;
      ops.downsize(1);
      return;
    case *LOGIC_MUX:
      if (ops[1] != ops[2] && ops[0] != getZero())
        return;
      ops[0] = ops[2];
      ops.downsize(1);
      return;
    default:
      dyno_unreachable("unsupported logic graph gate");
    }
  }

  LogicBitRef createGate(DialectOpcode opc, ArrayRef<LogicBitRef> operands) {
    SmallVec<LogicBitRef, 3> ops{Range{operands}};
    bool inverted = normalizeGate(opc, ops);
    simplifyGate(opc, ops);
    LogicBitRef res = ops.size() == 1 ? ops[0] : createGateRaw(opc, ops);
    return inverted ? res.inverted() : res;
  }

  LogicBitRef createAND(LogicBitRef lhs, LogicBitRef rhs) {
    if (auto simple = simplifyAND(lhs, rhs))
      return simple;
    if (rhs < lhs)
      std::swap(lhs, rhs);
    return createGateRaw(OP_AND, {lhs, rhs});
  }
  LogicBitRef createNAND(LogicBitRef lhs, LogicBitRef rhs) {
    return createAND(lhs, rhs).inverted();
  }
  LogicBitRef createOR(LogicBitRef lhs, LogicBitRef rhs) {
    return createAND(lhs.inverted(), rhs.inverted()).inverted();
  }
  LogicBitRef createNOR(LogicBitRef lhs, LogicBitRef rhs) {
    return createAND(lhs.inverted(), rhs.inverted());
  }
  LogicBitRef createXOR(LogicBitRef lhs, LogicBitRef rhs) {
    return createOR(createAND(lhs, rhs.inverted()),
                    createAND(lhs.inverted(), rhs));
  }
  LogicBitRef createXNOR(LogicBitRef lhs, LogicBitRef rhs) {
    return createXOR(lhs, rhs).inverted();
  }
  LogicBitRef createNOT(LogicBitRef lhs) { return lhs.inverted(); }
  LogicBitRef createMUX(LogicBitRef sel, LogicBitRef trueV,
                        LogicBitRef falseV) {
    return createOR(createAND(sel, trueV), createAND(sel.inverted(), falseV));
  }

  void removeDeadGates() {
    SmallVec<InstrRef, 64> gateInstrs;
    for (InstrRef instr : block())
      gateInstrs.push_back(instr);
    for (InstrRef instr : Range{gateInstrs}.reverse()) {
      if (useCounts[instr.def(0).as<LogicBitRef>().nonInverted()])
        continue;
      for (auto op : instr.others())
        --useCounts[op.as<LogicBitRef>().nonInverted()];
      ctx.destroyInstr(instr);
    }
  }

  void rebuildUseCounts() {
    useCounts.clear();
    useCounts.resize(bits().numIDs() >> LogicBitRef::ID_SHIFT);
    for (auto instr : block())
      for (auto op : instr.others())
        ++useCounts[op.as<LogicBitRef>().nonInverted()];
    for (auto io : outputs)
      ++useCounts[io.bit.nonInverted()];
  }

  void rebuildHeights() {
    heights.clear();
    heights.resize(bits().numIDs() >> LogicBitRef::ID_SHIFT);
    for (auto instr : block()) {
      unsigned height = 0;
      for (auto op : instr.others())
        height = std::max(height, getHeight(op.as<LogicBitRef>()));
      heights[instr.def(0).as<LogicBitRef>()] = height + 1;
    }
  }

  void reset() {
    dedupeMap.clear();
    ctx.reset();
    inputs.clear();
    outputs.clear();
    useCounts.clear();
    heights.clear();
    blockRef = core.createBlock();
    zero = createBit();
    assert(zero.idx() == 0);
  }
};

class LogicGraphObj {
public:
  InstrDefUse defUse;
  LogicGraph graph;

  LogicGraphObj(ObjRef<LogicGraphObj>) : graph(nullptr) {}
  LogicGraphObj(ObjRef<LogicGraphObj>, SymbolStore *symbols) : graph(symbols) {}
  LogicGraphObj(ObjRef<LogicGraphObj>, FatObjRef<LogicGraphObj> other)
      : graph(other->graph) {}
};

class LogicGraphRef : public FatObjRef<LogicGraphObj>,
                      public InstrDefUseMixin<LogicGraphRef> {
public:
  using FatObjRef<LogicGraphObj>::FatObjRef;
  LogicGraphRef(FatObjRef<LogicGraphObj> ref) : FatObjRef<LogicGraphObj>(ref) {}
  LogicGraphRef(nullref_t) : FatObjRef<LogicGraphObj>(nullref) {}

  void rebuildInputs();
  void rebuildOutputs();
  void rebuildUseCounts();
  void rebuildHeights();
  void rebuildCaches();
};

class LogicGraphInputIRef : public OpcodeInstrRef<InstrRef, LOGIC_GRAPH_INPUT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  unsigned getNumBits() const { return getNumDefs(); }
  auto bits() { return Range{defs()}.as<LogicBitRef>(); }
  WireRef val() const { return other(0).as<WireRef>(); }
  LogicGraphRef graph() const { return other(1).as<LogicGraphRef>(); }
};

class LogicGraphOutputIRef
    : public OpcodeInstrRef<InstrRef, LOGIC_GRAPH_OUTPUT> {
public:
  using OpcodeInstrRef::OpcodeInstrRef;

  unsigned getNumBits() const { return getNumOthers() - 1; }
  auto values() {
    return Range{others()}.drop_front().transform(
        [](size_t, OperandRef op) { return op->fat(); });
  }
  LogicGraphRef graph() const { return other(0).as<LogicGraphRef>(); }
  WireRef val() const { return def(0).as<WireRef>(); }
};

inline void LogicGraphRef::rebuildInputs() {
  bool found = false;
  for (auto use : uses()) {
    if (use.instr().isOpc(LOGIC_GRAPH_INPUT)) {
      found = true;
      break;
    }
  }
  if (!found)
    return;

  auto &graph = (*this)->graph;
  graph.inputs.clear();
  for (auto use : uses()) {
    auto instr = use.instr();
    if (!instr.isOpc(LOGIC_GRAPH_INPUT))
      continue;
    LogicGraphInputIRef ir{instr};
    for (auto [i, bit] : Range{ir.bits()}.enumerate())
      graph.inputs.emplace_back(LogicIO{bit, ir.def(i)});
  }
}

inline void LogicGraphRef::rebuildOutputs() {
  bool found = false;
  for (auto use : uses()) {
    if (use.instr().isOpc(LOGIC_GRAPH_OUTPUT)) {
      found = true;
      break;
    }
  }
  if (!found)
    return;

  auto &graph = (*this)->graph;
  graph.outputs.clear();
  for (auto use : uses()) {
    auto instr = use.instr();
    if (!instr.isOpc(LOGIC_GRAPH_OUTPUT))
      continue;
    LogicGraphOutputIRef ir{instr};
    for (auto [i, val] : Range{ir.values()}.enumerate()) {
      auto bit = val.dyn_as<LogicBitRef>();
      if (!bit) {
        auto asConst = val.as<ConstantRef>();
        bit = asConst.getBit(0) == FourState::S1 ? graph.getOne()
                                                 : graph.getZero();
      }
      graph.outputs.emplace_back(LogicIO{bit, ir.other(i + 1)});
    }
  }
}

inline void LogicGraphRef::rebuildUseCounts() {
  (*this)->graph.rebuildUseCounts();
}

inline void LogicGraphRef::rebuildHeights() { (*this)->graph.rebuildHeights(); }

inline void LogicGraphRef::rebuildCaches() {
  rebuildInputs();
  rebuildOutputs();
  rebuildUseCounts();
  rebuildHeights();
}

template <> struct ObjTraits<LogicGraphObj> {
  using FatRefT = LogicGraphRef;
  static constexpr DialectType ty{LOGIC_GRAPH};
};

} // namespace dyno
