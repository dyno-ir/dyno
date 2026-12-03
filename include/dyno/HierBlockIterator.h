#pragma once

#include "dyno/CFG.h"
#include "support/Ranges.h"
#include <iterator>

namespace dyno {

class StableBlockIterator {
private:
  CFG *cfg;
  InstrRef cur;

public:
  StableBlockIterator(CFG &cfg, InstrRef cur) : cfg(&cfg), cur(cur) {}
  StableBlockIterator(CFG &cfg) : cfg(&cfg), cur(nullref) {}
  StableBlockIterator(BlockRef_iterator_base it)
      : cfg(&it.blockRef().getCFG()),
        cur(it == it.blockRef().end() ? nullref : *it) {}

  using iterator_category = std::bidirectional_iterator_tag;
  using value_type = InstrRef;
  using pointer = value_type *;
  using reference = value_type;
  using difference_type = ptrdiff_t;

  StableBlockIterator &operator++() {
    assert(cfg->contains(cur));
    auto it = std::next(BlockRef_iterator<true>{(*cfg)[cur]});
    if (it == it.blockRef().end())
      cur = nullref;
    else
      cur = *it;
    return *this;
  }
  StableBlockIterator &operator--() {
    assert(cfg->contains(cur));
    cur = *std::prev(BlockRef_iterator<true>{(*cfg)[cur]});
    return *this;
  }
  StableBlockIterator operator++(int) {
    auto temp(*this);
    ++(*this);
    return temp;
  }
  StableBlockIterator operator--(int) {
    auto temp(*this);
    --(*this);
    return temp;
  }

  InstrRef operator*() const { return cur; }
  InstrRef *operator->() { return &cur; }
  InstrRef instr() const { return cur; }

  friend bool operator==(StableBlockIterator lhs, StableBlockIterator rhs) {
    return lhs.cur == rhs.cur && lhs.cfg == rhs.cfg;
  }
  bool isEnd() { return cur == nullref; }

  CFG &getCFG() { return *cfg; }
  BlockRef blockRef() { return (*cfg)[cur].blockRef(); }
  BlockRef_iterator_base getBlockIter() { return (*cfg)[cur]; }
};

class StableBlockWithEndIterator
    : public append_iterator<StableBlockIterator, const InstrRef *> {
  using Base = append_iterator<StableBlockIterator, const InstrRef *>;
  inline static const InstrRef blockEndSentinel = InstrRef{nullref};

  BlockRef block;

  StableBlockWithEndIterator(BlockRef block, bool atEnd)
      : Base(StableBlockIterator{block.end()}, StableBlockIterator{block.end()},
             &blockEndSentinel, &blockEndSentinel + 1, atEnd),
        block(block) {}

public:
  explicit StableBlockWithEndIterator(BlockRef block)
      : Base(StableBlockIterator{block.begin()},
             StableBlockIterator{block.end()}, &blockEndSentinel,
             &blockEndSentinel + 1, false),
        block(block) {}
  explicit StableBlockWithEndIterator(BlockRef_iterator_base it)
      : Base(StableBlockIterator{it}, StableBlockIterator{it.blockRef().end()},
             &blockEndSentinel, &blockEndSentinel + 1, false),
        block(it.blockRef()) {}

  static StableBlockWithEndIterator makeEnd(BlockRef block) {
    return StableBlockWithEndIterator{block, true};
  }

  BlockRef blockRef() const { return block; }

  StableBlockWithEndIterator &operator++() {
    Base::operator++();
    return *this;
  }
  StableBlockWithEndIterator operator++(int) {
    StableBlockWithEndIterator tmp(*this);
    ++(*this);
    return tmp;
  }
  StableBlockWithEndIterator &operator--() {
    Base::operator--();
    return *this;
  }
  StableBlockWithEndIterator operator--(int) {
    StableBlockWithEndIterator tmp(*this);
    --(*this);
    return tmp;
  }

};

template <typename BlockIt> class HierBlockRangeIterBase {
  BlockIt it;
  uint32_t depth = 0;

public:
  using iterator_category = std::forward_iterator_tag;
  using reference = InstrRef;
  using value_type = InstrRef;
  using difference_type = int;

  HierBlockRangeIterBase(BlockIt it) : it(it) {}

  HierBlockRangeIterBase &operator++() {
    auto isNonEmptyBlockRef = [](Operand &opRef) {
      return opRef.template is<BlockRef>() && !opRef.as<BlockRef>().empty();
    };
    auto current = *it;
    if (current) {
      auto blockIt =
          std::find_if(*current.def_begin(), *current.def_end(),
                       isNonEmptyBlockRef);
      if (blockIt != *current.def_end()) {
        depth++;
        it = BlockIt{blockIt->template as<BlockRef>().begin()};
        return *this;
      }
    }

    auto prev = it++;

    while (isBlockItEnd() && depth != 0) {
      auto def = *prev.blockRef().def();
      auto instr = def.instr();

      it = BlockIt{prev.blockRef().getCFG()[instr]};
      auto current = *it;
      auto blockIt = std::find_if(
          std::next(def), *current.def_end(), isNonEmptyBlockRef);
      if (blockIt != *current.def_end()) {
        it = BlockIt{blockIt->template as<BlockRef>().begin()};
        break;
      }

      depth--;
      prev = it++;
    }

    return *this;
  }

  HierBlockRangeIterBase operator++(int) {
    auto temp{*this};
    ++(*this);
    return temp;
  }

  InstrRef operator*() { return *it; }
  InstrRef *operator->() { return it.decltype(it)::operator->(); }

  friend bool operator==(HierBlockRangeIterBase lhs,
                         HierBlockRangeIterBase rhs) {
    assert(!(lhs.isBlockItEnd() && rhs.isBlockItEnd()) ||
           (lhs.depth == rhs.depth));
    return lhs.it == rhs.it && lhs.depth == rhs.depth;
  }

  bool isEnd() { return depth == 0 && isBlockItEnd(); }
  uint32_t getDepth() const { return depth; }

private:
  bool isBlockItEnd() {
    if constexpr (requires { it.isEnd(); })
      return it.isEnd();
    else
      return it == BlockIt::makeEnd(it.blockRef());
  }
};

using HierBlockRangeIter = HierBlockRangeIterBase<BlockRef_iterator<true>>;
using StableHierBlockRangeIter = HierBlockRangeIterBase<StableBlockIterator>;

class HierBlockRange {
public:
  BlockRef block;
  HierBlockRange(BlockRef block) : block(block) {}
  HierBlockRangeIter begin() { return HierBlockRangeIter{block.begin()}; }
  HierBlockRangeIter end() { return HierBlockRangeIter{block.end()}; }
};

class StableHierBlockRange {
public:
  BlockRef block;
  StableHierBlockRange(BlockRef block) : block(block) {}
  StableHierBlockRangeIter begin() {
    return StableHierBlockRangeIter{block.begin()};
  }
  StableHierBlockRangeIter end() {
    return StableHierBlockRangeIter{block.end()};
  }
};

using StableHierBlockRangeIterWithEnd =
    HierBlockRangeIterBase<StableBlockWithEndIterator>;

class StableHierBlockRangeWithEnd {
public:
  BlockRef block;
  StableHierBlockRangeWithEnd(BlockRef block) : block(block) {}
  StableHierBlockRangeIterWithEnd begin() {
    return StableHierBlockRangeIterWithEnd{StableBlockWithEndIterator{block}};
  }
  StableHierBlockRangeIterWithEnd end() {
    return StableHierBlockRangeIterWithEnd{
        StableBlockWithEndIterator::makeEnd(block)};
  }
};

} // namespace dyno
