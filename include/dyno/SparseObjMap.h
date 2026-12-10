#pragma once
#include "dyno/ObjMap.h"
#include "support/Optional.h"
#include "support/Utility.h"
#include <cstdint>
#include <utility>

namespace dyno {
// For big sparse values and/or fast iteration through sparse KV pairs. Remaps
// ObjID to dense numbering of all inserted objects.
template <typename Obj, typename Value> class SparseObjMap {
  using ObjRefT = ObjRef<Obj>;
  using KVPair = std::pair<ObjRefT, Value>;
  ObjMapVec<Obj, Optional<uint32_t>> index;
  Vec<KVPair> object;

public:
  auto begin() { return object.begin(); }
  auto end() { return object.end(); }
  auto begin() const { return object.begin(); }
  auto end() const { return object.end(); }

  KVPair *find(ObjRefT ref) {
    auto idx = index[ref];
    if (!idx)
      return nullptr;
    return &object[*idx];
  }
  KVPair *find_ensure(ObjRefT ref) {
    ensureIndex(ref);
    return find(ref);
  }

  KVPair *insert(ObjRefT key, auto &&...valueArgs) {
    auto &slot = index[key];
    assert(!slot);
    slot = object.size();
    return &object.emplace_back(std::move(key), DYNO_FWD(valueArgs));
  }

  KVPair *insert_ensure(ObjRefT key, auto &&...valueArgs) {
    ensureIndex(key);
    return insert(key, DYNO_FWD(valueArgs));
  }

  Value &operator[](ObjRefT ref) {
    auto &slot = index[ref];
    if (!slot) {
      slot = object.size();
      return object.emplace_back(ref, Value{}).second;
    }
    return object[*slot].second;
  }

  std::pair<bool, KVPair *> findOrInsert(ObjRefT key, auto &&func) {
    auto &slot = index[key];
    if (slot)
      return std::make_pair(true, &object[*slot]);
    return std::make_pair(false, insert(key, func()));
  }
  std::pair<bool, KVPair *> findOrInsert_ensure(ObjRefT key, auto &&func) {
    ensureIndex(key);
    return findOrInsert(key, std::forward<decltype(func)>(func));
  }

  void erase(ObjRefT ref) {
    assert(index[ref]);
    erase_if_exists(ref);
  }
  void erase_if_exists(ObjRefT ref) {
    auto &slot = index[ref];
    if (!slot)
      return;
    auto it = object.begin() + *slot;
    if (object.erase_unordered(it)) {
      index[it->first] = *slot;
    }
    slot = nullopt;
  }

  void ensureIndex(ObjRefT ref) {
    if (!index.inRange(ref))
      index.resize(ceil_to_pow2(ref.getObjID().num + 1), nullopt);
  }
  void resize(uint32_t numIDs) { index.resize(numIDs, nullopt); }
  void clear() {
    index.clear();
    object.clear();
  }
};

}; // namespace dyno
