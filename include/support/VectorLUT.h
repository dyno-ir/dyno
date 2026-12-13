#pragma once

#include "support/Optional.h"
#include "support/SmallVec.h"
#include <cassert>
#include <optional>
#include <utility>

template <typename T> class VectorLUT {
public:
  using value_type = T;
  using reference = T &;
  using pointer = T *;
  using const_reference = const T &;
  using const_pointer = const T *;
  using Container = Vec<dyno::Optional<T>>;

private:
  size_t base = 0;
  Container data;

public:
  void ensure(size_t idx) {
    if (data.size() == 0) {
      base = idx;
    }
    if (idx < base) {
      Container newVec;
      newVec.resize_safe(data.size() + base - idx);
      std::move(data.begin(), data.end(), newVec.begin() + base - idx);

      data = std::move(newVec);
      base = idx;
    } else if (idx - base >= data.size()) {
      data.resize_safe(idx - base + 1);
    }
  }

  T &insert(size_t k, T &&value) {
    ensure(k);
    auto &entry = data[k - base];
    assert(!entry);
    entry = std::move(value);
    return *entry;
  }
  void insertOrAssign(size_t k, T &&value) {
    ensure(k);
    auto &entry = data[k - base];
    entry = std::move(value);
  }
  dyno::Optional<T> &find(size_t k) {
    ensure(k);
    return data[k - base];
  }

  auto entries() {
    auto b = base;
    return Range{data}.transform(
        [b](size_t i, dyno::Optional<T> &entry)
            -> std::optional<std::pair<size_t, T>> {
          if (!entry)
            return std::nullopt;
          return std::make_pair(b + i, *entry);
        }).discard_optional();
  }
  void clear() {
    base = 0;
    data.clear();
  }
};
