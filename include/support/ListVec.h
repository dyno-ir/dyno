#pragma once

#include "support/Ranges.h"
#include "support/SmallVec.h"
#include <cassert>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <type_traits>
#include <utility>

template <typename T, template <typename> typename Container = Vec>
class ListVec {
  struct Node {
    uint32_t prev;
    uint32_t next;
    T val;
  };

  Container<Node> nodes;
  bool sorted = true;

  Node &node(uint32_t pos) { return nodes[pos]; }
  const Node &node(uint32_t pos) const { return nodes[pos]; }

  void link(uint32_t pos, uint32_t before) {
    uint32_t after = node(before).prev;
    node(pos).prev = after;
    node(pos).next = before;
    node(after).next = pos;
    node(before).prev = pos;
  }

  void detach(uint32_t pos) {
    node(node(pos).prev).next = node(pos).next;
    node(node(pos).next).prev = node(pos).prev;
  }

  template <typename... Args>
  uint32_t emplace(uint32_t before, Args &&...args) {
    assert(before < nodes.size() && isLinked(before));
    uint32_t pos = nodes.size();
    sorted = sorted && before == 0;
    nodes.emplace_back(0, 0, T(std::forward<Args>(args)...));
    link(pos, before);
    return pos;
  }

public:
  using value_type = T;
  static constexpr uint32_t sentinel = 0;

  template <bool Const> class iterator_impl {
    friend class ListVec;
    template <bool> friend class iterator_impl;
    using ListT = std::conditional_t<Const, const ListVec, ListVec>;

    ListT *list = nullptr;
    uint32_t pos = 0;

    iterator_impl(ListT *list, uint32_t pos) : list(list), pos(pos) {}

  public:
    using iterator_category = std::bidirectional_iterator_tag;
    using value_type = T;
    using difference_type = std::ptrdiff_t;
    using pointer = std::conditional_t<Const, const T *, T *>;
    using reference = std::conditional_t<Const, const T &, T &>;

    iterator_impl() = default;
    operator iterator_impl<true>() const
      requires(!Const)
    {
      return {list, pos};
    }

    reference operator*() const { return list->node(pos).val; }
    pointer operator->() const { return &list->node(pos).val; }
    uint32_t getPos() const { return pos; }

    iterator_impl getNext() { return {list, list->node(pos).next}; }
    iterator_impl getPrev() { return {list, list->node(pos).prev}; }

    iterator_impl &operator++() {
      pos = list->node(pos).next;
      return *this;
    }
    iterator_impl operator++(int) {
      iterator_impl tmp(*this);
      ++(*this);
      return tmp;
    }
    iterator_impl &operator--() {
      pos = list->node(pos).prev;
      return *this;
    }
    iterator_impl operator--(int) {
      iterator_impl tmp(*this);
      --(*this);
      return tmp;
    }

    friend bool operator==(const iterator_impl &a, const iterator_impl &b) {
      return a.list == b.list && a.pos == b.pos;
    }

    bool isLinked() const { return list->isLinked(pos); }
    bool isFront() const { return list->isFront(pos); }
    bool isBack() const { return list->isBack(pos); }

    void unlink()
      requires(!Const)
    {
      list->unlink(pos);
    }
    bool erase()
      requires(!Const)
    {
      return list->erase(pos);
    }
    void moveBefore(iterator_impl before)
      requires(!Const)
    {
      list->moveBefore(pos, before.pos);
    }
    void moveAfter(iterator_impl after)
      requires(!Const)
    {
      list->moveAfter(pos, after.pos);
    }
    void moveToFront()
      requires(!Const)
    {
      list->moveToFront(pos);
    }
    void moveToBack()
      requires(!Const)
    {
      list->moveToBack(pos);
    }

    template <typename... Args>
    iterator_impl emplacePrev(Args &&...args)
      requires(!Const)
    {
      return {list, list->emplacePrev(pos, std::forward<Args>(args)...)};
    }
    template <typename... Args>
    iterator_impl emplaceNext(Args &&...args)
      requires(!Const)
    {
      return {list, list->emplaceNext(pos, std::forward<Args>(args)...)};
    }
    iterator_impl insertPrev(const T &val)
      requires(!Const)
    {
      return emplacePrev(val);
    }
    iterator_impl insertNext(const T &val)
      requires(!Const)
    {
      return emplaceNext(val);
    }
  };

  using iterator = iterator_impl<false>;
  using const_iterator = iterator_impl<true>;
  static_assert(std::bidirectional_iterator<iterator>);
  static_assert(std::bidirectional_iterator<const_iterator>);

  ListVec() : ListVec(T()) {}
  explicit ListVec(T sentinelVal) {
    nodes.emplace_back(0, 0, std::move(sentinelVal));
  }

  uint32_t size() const { return nodes.size() - 1; }
  bool empty() const { return size() == 0; }
  bool isSorted() const { return sorted; }

  iterator begin() { return {this, node(sentinel).next}; }
  iterator end() { return {this, sentinel}; }
  const_iterator begin() const { return {this, node(sentinel).next}; }
  const_iterator end() const { return {this, sentinel}; }

  iterator at(uint32_t pos) {
    assert(pos < nodes.size());
    return {this, pos};
  }
  const_iterator at(uint32_t pos) const {
    assert(pos < nodes.size());
    return {this, pos};
  }

  T &operator[](uint32_t pos) { return node(pos).val; }
  const T &operator[](uint32_t pos) const { return node(pos).val; }

  uint32_t getFirst() const { return node(sentinel).next; }
  uint32_t getLast() const { return node(sentinel).prev; }
  uint32_t getNext(uint32_t pos) const { return node(pos).next; }
  uint32_t getPrev(uint32_t pos) const { return node(pos).prev; }

  bool isFront(uint32_t pos) const {
    assert(pos != sentinel);
    return pos == getFirst();
  }
  bool isBack(uint32_t pos) const {
    assert(pos != sentinel);
    return pos == getLast();
  }

  T &front() { return (*this)[getFirst()]; }
  T &back() { return (*this)[getLast()]; }
  const T &front() const { return (*this)[getFirst()]; }
  const T &back() const { return (*this)[getLast()]; }

  auto unordered() {
    return Range{nodes.begin() + 1, nodes.end()}.tf(
        [](Node &n) -> T & { return n.val; });
  }
  auto unordered() const {
    return Range{nodes.begin() + 1, nodes.end()}.tf(
        [](const Node &n) -> const T & { return n.val; });
  }

  template <typename... Args>
  uint32_t emplacePrev(uint32_t pos, Args &&...args) {
    return emplace(pos, std::forward<Args>(args)...);
  }
  template <typename... Args>
  uint32_t emplaceNext(uint32_t pos, Args &&...args) {
    return emplace(node(pos).next, std::forward<Args>(args)...);
  }
  template <typename... Args> uint32_t emplace_back(Args &&...args) {
    return emplace(sentinel, std::forward<Args>(args)...);
  }
  template <typename... Args> uint32_t emplace_front(Args &&...args) {
    return emplace(getFirst(), std::forward<Args>(args)...);
  }

  uint32_t insertPrev(uint32_t pos, const T &val) {
    return emplacePrev(pos, val);
  }
  uint32_t insertNext(uint32_t pos, const T &val) {
    return emplaceNext(pos, val);
  }
  uint32_t push_back(const T &val) { return emplace_back(val); }
  uint32_t push_back(T &&val) { return emplace_back(std::move(val)); }
  uint32_t push_front(const T &val) { return emplace_front(val); }

  bool isLinked(uint32_t pos) const {
    return pos == sentinel || node(pos).next != pos;
  }

  void unlink(uint32_t pos) {
    assert(pos != sentinel && pos < nodes.size());
    detach(pos);
    node(pos).prev = pos;
    node(pos).next = pos;
    sorted = false;
  }

  void moveBefore(uint32_t pos, uint32_t before) {
    assert(pos != sentinel && before < nodes.size() && isLinked(before));
    if (pos == before || node(pos).next == before)
      return;
    detach(pos);
    link(pos, before);
    sorted = false;
  }
  void moveAfter(uint32_t pos, uint32_t after) {
    assert(after < nodes.size() && isLinked(after));
    moveBefore(pos, node(after).next);
  }
  void moveToFront(uint32_t pos) { moveBefore(pos, getFirst()); }
  void moveToBack(uint32_t pos) { moveBefore(pos, sentinel); }

  bool erase(uint32_t pos) {
    assert(pos != sentinel && pos < nodes.size());
    detach(pos);
    if (!nodes.erase_unordered(nodes.begin() + pos))
      return false;
    if (node(pos).next == nodes.size()) {
      node(pos).prev = pos;
      node(pos).next = pos;
    } else {
      node(node(pos).prev).next = pos;
      node(node(pos).next).prev = pos;
    }
    sorted = false;
    return true;
  }

  void pop_back() { erase(getLast()); }
  void pop_front() { erase(getFirst()); }

  void sort(std::invocable<T &, uint32_t> auto &&onMove) {
    if (sorted)
      return;
    Container<Node> sortedNodes;
    sortedNodes.reserve(nodes.size());
    sortedNodes.emplace_back(0, 0, std::move(node(sentinel).val));
    uint32_t newPos = 1;
    for (uint32_t pos = getFirst(); pos != sentinel;
         pos = node(pos).next, ++newPos) {
      sortedNodes.emplace_back(newPos - 1, newPos + 1,
                               std::move(node(pos).val));
      if (pos != newPos)
        onMove(sortedNodes.back().val, newPos);
    }
    uint32_t numLinked = newPos - 1;
    sortedNodes[0].next = numLinked ? 1 : 0;
    sortedNodes[0].prev = numLinked;
    sortedNodes.back().next = sentinel;
    for (uint32_t pos = 1; pos < nodes.size(); ++pos) {
      if (isLinked(pos))
        continue;
      sortedNodes.emplace_back(newPos, newPos, std::move(node(pos).val));
      if (pos != newPos)
        onMove(sortedNodes.back().val, newPos);
      ++newPos;
    }
    nodes = std::move(sortedNodes);
    sorted = numLinked == size();
  }
  void sort() {
    sort([](T &, uint32_t) {});
  }

  void clear() {
    nodes.downsize(1);
    node(sentinel).prev = sentinel;
    node(sentinel).next = sentinel;
    sorted = true;
  }

  void reserve(uint32_t count) { nodes.reserve(count + 1); }
};
