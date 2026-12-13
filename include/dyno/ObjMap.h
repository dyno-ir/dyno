#pragma once

#include "dyno/Obj.h"
#include "support/DynBitSet.h"
#include "support/SmallVec.h"
#include <cassert>
#include <support/Ranges.h>

namespace dyno {

template <typename K, typename Container> class ObjMap {
  using Traits = ObjTraits<K>;

public:
  Container elements;
  using key_type = K;
  using V = Container::value_type;
  using value_type = V;

  void ensure(ObjRef<K> ref) {
    if (inRange(ref)) [[likely]] {
      return;
    }
    resize(ceil_to_pow2(ref.getObjID().num + 1));
  }

  bool inRange(ObjRef<K> ref) const { return ref.getObjID() < elements.size(); }

  void reserve(size_t sz) { elements.reserve(sz); }

  void resize(size_t sz) { elements.resize(sz); }

  void resize(size_t sz, const V &v) { elements.resize(sz, v); }

  void clear() { elements.clear(); }

  size_t size() { return elements.size(); }

  /*template <typename VV> void sync(ObjMapVec<K, VV> &o) { resize(o.size());
   * }*/
  using value_reference = decltype(elements)::reference;

  value_reference operator[](ObjRef<K> ref) {
    assert(inRange(ref));
    return elements[ref.getObjID()];
  }
  decltype(auto) operator[](ObjRef<K> ref) const {
    assert(inRange(ref));
    return elements[ref.getObjID()];
  }

  V *find(ObjRef<K> ref) {
    if (inRange(ref)) {
      auto &elem = elements[ref.getObjID()];
      if constexpr (requires { static_cast<bool>(elem); }) {
        if (static_cast<bool>(elem))
          return &elem;
      } else {
        return &elem;
      }
    }
    return nullptr;
  }

  const V *find(ObjRef<K> ref) const { const_cast<ObjMap *>(this)->find(ref); }

  value_reference get_ensure(ObjRef<K> ref) {
    ensure(ref);
    return this->operator[](ref);
  }

  class iterator {
    Container::iterator ptr;
    ObjID::num_t idx;

  public:
    using value_type =
        std::pair<ObjRef<K>, typename decltype(elements)::value_type>;
    using difference_type = std::ptrdiff_t;
    using reference =
        std::pair<ObjRef<K>, typename decltype(elements)::reference>;
    using pointer = std::pair<ObjRef<K>, typename decltype(elements)::pointer>;
    using iterator_category = std::random_access_iterator_tag;

    explicit iterator(Container::iterator ptr, ObjID::num_t idx)
        : ptr(ptr), idx(idx) {}

    iterator &operator++() {
      ++ptr;
      ++idx;
      return *this;
    }
    iterator operator++(int) {
      auto tmp{*this};
      ++ptr;
      ++idx;
      return tmp;
    }

    iterator &operator--() {
      --ptr;
      --idx;
      return *this;
    }
    iterator operator--(int) {
      auto tmp{*this};
      --ptr;
      --idx;
      return tmp;
    }

    iterator &operator+=(difference_type n) {
      ptr += n;
      idx += n;
      return *this;
    }
    iterator &operator-=(difference_type n) {
      ptr -= n;
      idx -= n;
      return *this;
    }

    reference operator*() const {
      return reference(ObjRef<K>{ObjID{idx}}, *ptr);
    }
    pointer operator->() const { return ptr; }

    iterator operator+(difference_type n) const {
      return iterator{ptr + n, idx + n};
    }
    iterator operator-(difference_type n) const {
      return iterator{ptr - n, idx - n};
    }

    difference_type operator-(const iterator &other) const {
      return ptr - other.ptr;
    }

    reference operator[](difference_type n) const { return *(ptr + n); }
    bool operator==(const iterator &other) const { return ptr == other.ptr; }
    auto operator<=>(const iterator &other) const { return ptr <=> other.ptr; }
  };

  auto begin() { return iterator{elements.begin(), 0}; }
  auto end() { return iterator{elements.end(), (uint32_t)elements.size()}; }
};

template <typename ObjMapT, uint32_t Shift>
class RemapObjMap {
  using K = typename ObjMapT::key_type;

  ObjMapT map;

  static ObjRef<K> remap(ObjRef<K> ref) {
    return ObjRef<K>{ObjID(ref.getObjID().num >> Shift)};
  }

public:
  using value_type = typename ObjMapT::value_type;

  void ensure(ObjRef<K> ref) { map.ensure(remap(ref)); }
  bool inRange(ObjRef<K> ref) { return map.inRange(remap(ref)); }
  void reserve(size_t sz) { map.reserve(sz); }
  void resize(size_t sz) { map.resize(sz); }
  void resize(size_t sz, const value_type &v) { map.resize(sz, v); }
  void clear() { map.clear(); }
  size_t size() { return map.size(); }

  value_type &operator[](ObjRef<K> ref) { return map[remap(ref)]; }
  const value_type &operator[](ObjRef<K> ref) const { return map[remap(ref)]; }
  value_type *find(ObjRef<K> ref) { return map.find(remap(ref)); }
  const value_type *find(ObjRef<K> ref) const {
    return const_cast<RemapObjMap *>(this)->find(ref);
  }
  value_type &get_ensure(ObjRef<K> ref) { return map.get_ensure(remap(ref)); }

  auto begin() { return map.begin(); }
  auto end() { return map.end(); }
};

template <typename K, typename V> struct ObjMapVecT {
  using type = ObjMap<K, Vec<V>>;
};
template <typename K> struct ObjMapVecT<K, bool> {
  using type = ObjMap<K, DynBitSet<Vec<uint64_t>>>;
};

template <typename K, typename V> using ObjMapVec = ObjMapVecT<K, V>::type;

} // namespace dyno
