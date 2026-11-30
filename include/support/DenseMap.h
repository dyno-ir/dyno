#pragma once
#include "support/ASAN.h"
#include "support/Bits.h"
#include "support/DenseMapInfo.h"
#include "support/InlineStorage.h"
#include "support/Ranges.h"
#include "support/SIMD.h"
#include "support/TemplateUtil.h"
#include "support/Utility.h"
#include <array>
#include <bit>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <iterator>
#include <memory>
#include <new>
#include <type_traits>
#include <utility>

template <typename Derived, typename K, typename Bucket, typename Iterator,
          typename CIterator>
class DenseSetMapBase {
public:
  using size_type = uint32_t;
  using iterator = Iterator;
  using const_iterator = CIterator;
  using key = K;

  size_type cap;
  size_type sz;

  Bucket *const &getBuckets() const {
    return static_cast<const Derived *>(this)->getBuckets();
  }
  Bucket *&getBuckets() { return static_cast<Derived *>(this)->getBuckets(); }
  Derived &self() { return *static_cast<Derived *>(this); }
  const Derived &cself() const { return *static_cast<const Derived *>(this); }

  DenseSetMapBase(size_type cap, size_type sz) : cap(cap), sz(sz) {}

  std::pair<bool, const_iterator> findImpl(const K &k) const {
    assert(!DenseMapInfo<K>::isEqual(k, DenseMapInfo<K>::getEmptyKey()) &&
           !DenseMapInfo<K>::isEqual(k, DenseMapInfo<K>::getTombstoneKey()));
    size_type bucketIndex = DenseMapInfo<K>::getHashValue(k) & (cap - 1);
    size_type startBucketIndex = bucketIndex;
    size_type offset = 1;

    bool sawTombstone = false;
    size_type seenTombstoneIdx;
    size_type seenTombstoneBucket;

    while (true) {
      if (auto entryIndex = getBuckets()[bucketIndex].find(k);
          entryIndex != Bucket::entriesPerBucket) {
        return std::make_pair(true, const_iterator{&getBuckets()[bucketIndex],
                                                   cap - bucketIndex,
                                                   entryIndex, offset});
      }
      if (!sawTombstone) {
        if (auto tombstoneIndex = getBuckets()[bucketIndex].find(
                DenseMapInfo<K>::getTombstoneKey());
            tombstoneIndex != Bucket::entriesPerBucket) {
          sawTombstone = true;
          seenTombstoneIdx = tombstoneIndex;
          seenTombstoneBucket = bucketIndex;
        }
      }
      if (auto emptyIndex =
              getBuckets()[bucketIndex].find(DenseMapInfo<K>::getEmptyKey());
          emptyIndex != Bucket::entriesPerBucket) {
        // if we already saw a tombstone, break to return that.
        if (sawTombstone)
          break;
        return std::make_pair(false, const_iterator{&getBuckets()[bucketIndex],
                                                    cap - bucketIndex,
                                                    emptyIndex, offset});
      }

      bucketIndex = (bucketIndex + offset) & (cap - 1);
      offset += 1;
      if (bucketIndex == startBucketIndex) [[unlikely]]
        break;
    }
    assert(sawTombstone && "hash map full?");
    return std::make_pair(false,
                          const_iterator{&getBuckets()[seenTombstoneBucket],
                                         cap - seenTombstoneBucket,
                                         seenTombstoneIdx, offset});
  }
  std::pair<bool, iterator> findImpl(const K &k) {
    auto [found, iter] = ((const DenseSetMapBase *)this)->findImpl(k);
    return std::make_pair(found, iterator(iter, getBuckets()));
  }

  const_iterator findEmptyImpl(const K &k, bool assertNotExist = true) const {
    assert(!DenseMapInfo<K>::isEqual(k, DenseMapInfo<K>::getEmptyKey()) &&
           !DenseMapInfo<K>::isEqual(k, DenseMapInfo<K>::getTombstoneKey()));
    size_type bucketIndex = DenseMapInfo<K>::getHashValue(k) & (cap - 1);
    size_type offset = 1;
    while (true) {

#if DYNO_ENABLE_DEBUG
      if (assertNotExist)
        if (auto entryIndex = getBuckets()[bucketIndex].find(k);
            entryIndex != Bucket::entriesPerBucket) {
          dyno_unreachable("key exists");
        }
#endif

      if (auto emptyIndex = getBuckets()[bucketIndex].findEmptyOrTombstone();
          emptyIndex != Bucket::entriesPerBucket) {
        return const_iterator{&getBuckets()[bucketIndex], cap - bucketIndex,
                              emptyIndex, offset};
      }

      bucketIndex = (bucketIndex + offset) & (cap - 1);
      offset += 1;
    }
  }
  iterator findEmptyImpl(const K &k, bool assertNotExist = true) {
    return iterator(
        ((const DenseSetMapBase *)this)->findEmptyImpl(k, assertNotExist),
        getBuckets());
  }

  template <std::invocable<Bucket *, size_type> T>
  void grow(T &&reinsertFunc, uint32_t newCap) {
    auto oldBuckets = getBuckets();
    auto oldCap = cap;

    getBuckets() = (Bucket *)::operator new[](
        sizeof(Bucket) * newCap, std::align_val_t(alignof(Bucket)));
    cap = newCap;
    std::uninitialized_default_construct_n(getBuckets(), cap);

    sz = 0;

    for (size_t i = 0; i < oldCap; i++) {
      size_type j = ~0;
      while ((j = oldBuckets[i].getNextValid(j)) != Bucket::entriesPerBucket) {
        reinsertFunc(&oldBuckets[i], j);
      }
    }
    self().deleteArr(oldBuckets);
  }

  template <std::invocable<Bucket *, size_type> T>
  bool growIfOversized(T &&reinsertFunc) {
    auto max = cap * Bucket::entriesPerBucket;
    auto pct = (max / 2) + (max / 4) + (max / 8) + (max / 16);
    if (sz >= pct) [[unlikely]] {
      grow(reinsertFunc, 2 * cap);
      return true;
    }
    return false;
  }

public:
  const_iterator begin() const {
    // maybe cache the ptr
    if (sz == 0)
      return end();
    auto it = const_iterator{getBuckets(), cap, ~0U};
    it.next();
    return it;
  }
  iterator begin() {
    return iterator(((const DenseSetMapBase *)this)->begin(), getBuckets());
  }
  const_iterator end() const {
    return const_iterator{getBuckets() + cap, 0, 0};
  }
  iterator end() {
    return iterator(((const DenseSetMapBase *)this)->end(), getBuckets());
  }

  const_iterator find(const K &k) const {
    auto [found, iter] = findImpl(k);
    return found ? iter : end();
  }
  iterator find(const K &k) {
    return iterator(((const DenseSetMapBase *)this)->find(k), getBuckets());
  }

  bool contains(const K &k) { return find(k) != end(); }

public:
  size_t size() const { return sz; }
  bool empty() const { return sz == 0; }
};

template <typename Bucket, typename K, typename size_type = uint32_t>
struct DenseSetMapIteratorBase {
  // could store index in alignment bits
  Bucket *bucket;
  size_type rem;
  size_type idx;

  void next() {
    if (size_type next = bucket->getNextValid(idx);
        next != Bucket::entriesPerBucket) [[likely]] {
      idx = next;
      return;
    }

    while (rem != 0) {
      bucket++;
      if (--rem == 0)
        break;

      if (size_type next = bucket->getNextValid(~0);
          next != Bucket::entriesPerBucket) {
        idx = next;
        return;
      }
    }

    idx = 0;
  }

public:
  static_assert(std::is_trivially_destructible_v<K>);

  DenseSetMapIteratorBase(const DenseSetMapIteratorBase &) = default;
  DenseSetMapIteratorBase(DenseSetMapIteratorBase &&) = default;
  DenseSetMapIteratorBase &operator=(const DenseSetMapIteratorBase &) = default;
  DenseSetMapIteratorBase &operator=(DenseSetMapIteratorBase &&) = default;
  DenseSetMapIteratorBase() = default;

  DenseSetMapIteratorBase(Bucket *bucket, size_type rem, size_type idx)
      : bucket(bucket), rem(rem), idx(idx) {}
  DenseSetMapIteratorBase(Bucket *bucket, size_type rem, size_type idx,
                          size_type)
      : bucket(bucket), rem(rem), idx(idx) {}

  DenseSetMapIteratorBase &operator++() {
    next();
    return *this;
  }
  DenseSetMapIteratorBase operator++(int) {
    DenseSetMapIteratorBase tmp{*this};
    ++(*this);
    return tmp;
  }

  bool operator==(const DenseSetMapIteratorBase &rhs) const {
    auto &lhs = *this;
    if (lhs.bucket != rhs.bucket)
      return false;
    assert(lhs.rem == rhs.rem);
    return rhs.idx == lhs.idx;
  }

  explicit operator bool() { return rem != 0; }

  const K &key() const { return bucket->keys[idx]; }
};

template <typename Bucket, typename K, typename V,
          typename size_type = uint32_t>
struct DenseMapIterator : public DenseSetMapIteratorBase<Bucket, K, size_type> {
public:
  using iterator_category = std::forward_iterator_tag;
  using value_type = std::pair<const K &, V &>;
  using difference_type = int;
  using pointer = const K *;
  using reference = const K &;

  using Base = DenseSetMapIteratorBase<Bucket, K, size_type>;
  using Base::Base;
  using Base::bucket;
  using Base::idx;
  using Base::rem;

  value_type operator*() const {
    return std::pair<const K &, V &>(bucket->keys[idx], bucket->values()[idx]);
  }
  // can't support this with non-contiguous key/val (maybe w proxy object)
  auto operator->() = delete;

  V &val() const { return (**this).second; }

  DenseMapIterator() = default;

  explicit DenseMapIterator(const DenseMapIterator<const Bucket, K, const V> &o,
                            Bucket *buckets)
      : DenseMapIterator(buckets + (o.bucket - buckets), o.rem, o.idx) {}
};

template <typename Bucket, typename K, typename size_type = uint32_t>
struct DenseSetIterator : public DenseSetMapIteratorBase<Bucket, K, size_type> {
public:
  using iterator_category = std::forward_iterator_tag;
  using value_type = const K &;
  using difference_type = int;
  using pointer = const K *;
  using reference = const K &;

  using Base = DenseSetMapIteratorBase<Bucket, K, size_type>;
  using Base::Base;
  using Base::bucket;
  using Base::idx;
  using Base::rem;

  value_type operator*() const { return bucket->keys[idx]; }
  pointer operator->() const { return &bucket->keys[idx]; };

  DenseSetIterator() = default;

  explicit DenseSetIterator(const DenseSetIterator<const Bucket, K> &o,
                            Bucket *)
      : DenseSetIterator(o) {}
};

template <typename Derived, typename K, typename V, typename Bucket,
          typename Iterator = DenseMapIterator<Bucket, K, V>,
          typename CIterator = DenseMapIterator<const Bucket, K, const V>>
class DenseMapBase
    : public DenseSetMapBase<Derived, K, Bucket, Iterator, CIterator> {
  using Base = DenseSetMapBase<Derived, K, Bucket, Iterator, CIterator>;

  void reinsertFunc(Bucket *bucket, Base::size_type j) {
    insert(std::move(bucket->keys[j]), std::move(bucket->values()[j]));
    std::destroy_at(&bucket->values()[j]);
  }

  bool growIfOversized() {
    return Base::growIfOversized(
        [&](Bucket *bucket, Base::size_type j) { reinsertFunc(bucket, j); });
  }

protected:
  using Base::cap;
  using Base::getBuckets;
  using Base::self;
  using Base::sz;

public:
  using iterator = Iterator;
  using const_iterator = CIterator;
  using size_type = Base::size_type;
  using bucket_type = Bucket;
  using Base::begin;
  using Base::end;

  void reserve(Base::size_type newCap) {
    // increase by inverse max fill: 1 / 0.9375 = 1.0667
    newCap = round_up_div(uint64_t(newCap) * 107, uint64_t(100));
    newCap = round_up_div(newCap, Bucket::entriesPerBucket);
    newCap = ceil_to_pow2(newCap);
    if (newCap <= cap)
      return;
    this->Base::grow(
        [&](Bucket *bucket, Base::size_type j) { reinsertFunc(bucket, j); },
        newCap);
  }

  iterator insert(const K &k, V &&v) {
    growIfOversized();
    auto iter = Base::findEmptyImpl(k);
    sz++;
    const_cast<K &>(iter.key()) = k;
    std::construct_at(&(*iter).second, std::move(v));
    return iter;
  }
  iterator insert(const K &k, const V &v) { return insert(k, V{v}); }
  template <typename It> void insert(Range<It> arr) {
    for (auto [k, v] : arr) {
      insert(k, v);
    }
  }

  iterator insertOrAssign(const K &k, V &&v) {
    auto [found, iter] = Base::findImpl(k);
    if (!found) {

      if (growIfOversized())
        return insert(k, std::move(v));

      sz++;
      const_cast<K &>(iter.key()) = k;
      std::construct_at(&(*iter).second, std::move(v));
    } else
      (*iter).second = std::move(v);
    return iter;
  }
  iterator insertOrAssign(const K &k, const V &v) {
    return insertOrAssign(k, V{v});
  }

  template <std::invocable T> auto findOrInsert(const K &k, T &&func) {
    auto [found, iter] = Base::findImpl(k);
    if (found)
      return std::make_pair(true, iter);

    if (growIfOversized())
      return std::make_pair(false, insert(k, func()));

    sz++;
    const_cast<K &>(iter.key()) = k;
    std::construct_at(&(*iter).second, std::move(func()));
    return std::make_pair(false, iter);
  }

  auto findOrInsert(const K &k, V &&newVal) {
    return findOrInsert(k, [&] { return std::move(newVal); });
  }

  auto findOrInsert(const K &k, const V &newVal) {
    return findOrInsert(k, V{newVal});
  }

  V &operator[](const K &k) {
    auto [found, it] = Base::findImpl(k);
    if (!found) {

      if (growIfOversized())
        return (*this)[k];

      sz++;
      const_cast<K &>(it.key()) = k;
      std::construct_at(&(*it).second);
    }
    return (*it).second;
  }

  void clear() {
    if (sz == 0)
      return;
    if constexpr (std::is_trivially_destructible_v<V>) {
      for (size_t i = 0; i < cap; i++)
        getBuckets()[i].setKeysEmpty();
      sz = 0;
      return;
    }

    auto it = begin();
    while (it != end()) {
      it = erase(it);
    }
    sz = 0;
  }

  iterator erase(iterator it) {
    assert(it != end());
    auto rv = std::next(it);
    const_cast<K &>(it.key()) = DenseMapInfo<K>::getTombstoneKey();
    std::destroy_at(&it.val());
    --sz;
    return rv;
  }

protected:
  void clearDelete() {
    if constexpr (std::is_trivially_destructible_v<V>)
      return;

    auto it = begin();
    while (it != end()) {
      it = erase(it);
    }
  }

  DenseMapBase(size_type cap, size_type sz) : Base(cap, sz) {}
};

template <typename Derived, typename K, typename Bucket>
class DenseSetBase : public DenseSetMapBase<Derived, K, Bucket,
                                            DenseSetIterator<const Bucket, K>,
                                            DenseSetIterator<const Bucket, K>> {
  using Base =
      DenseSetMapBase<Derived, K, Bucket, DenseSetIterator<const Bucket, K>,
                      DenseSetIterator<const Bucket, K>>;

protected:
  using Base::cap;
  using Base::getBuckets;
  using Base::self;
  using Base::sz;

  bool growIfOversized() {
    return Base::growIfOversized([&](Bucket *bucket, size_type j) {
      insert(std::move(bucket->keys[j]));
    });
  }

public:
  using iterator = Base::iterator;
  using size_type = Base::size_type;
  using bucket_type = Bucket;
  using Base::begin;
  using Base::end;

  void reserve(Base::size_type newCap) {
    // increase by inverse max fill: 1 / 0.9375 = 1.0667
    newCap = round_up_div(uint64_t(newCap) * 107, uint64_t(100));
    newCap = round_up_div(newCap, Bucket::entriesPerBucket);
    newCap = ceil_to_pow2(newCap);
    if (newCap <= cap)
      return;
    this->Base::grow(
        [&](Bucket *bucket, Base::size_type j) {
          insert(std::move(bucket->keys[j]));
        },
        newCap);
  }

  iterator insert(const K &k) {
    growIfOversized();
    auto iter = Base::findEmptyImpl(k);
    sz++;
    const_cast<K &>(iter.key()) = k;
    return iter;
  }

  template <typename It> void insert(Range<It> arr) {
    for (const K &elem : arr) {
      insert(elem);
    }
  }

  auto findOrInsert(const K &k) {
    auto [found, iter] = Base::findImpl(k);
    if (found)
      return std::make_pair(true, iter);

    if (growIfOversized())
      return std::make_pair(false, insert(k));

    sz++;
    const_cast<K &>(iter.key()) = k;
    return std::make_pair(false, iter);
  }

  template <typename It> void findOrInsert(Range<It> arr) {
    for (const K &elem : arr) {
      findOrInsert(elem);
    }
  }

  void clear() {
    if (sz == 0)
      return;
    for (size_t i = 0; i < cap; i++)
      getBuckets()[i].setKeysEmpty();
    sz = 0;
  }
  iterator erase(iterator it) {
    assert(it != end());
    auto rv = std::next(it);
    const_cast<K &>(it.key()) = DenseMapInfo<K>::getTombstoneKey();
    --sz;
    return rv;
  }

  DenseSetBase(size_type cap, size_type sz) : Base(cap, sz) {}
};

template <typename K, typename size_type = uint32_t> struct DenseSetBucket {
#define SIMD_DENSE_MAP 1
#if defined(__clang__) && SIMD_DENSE_MAP
  static constexpr size_type entriesPerBucket =
      std::max<size_type>(SIMD_WIDTH / size_type(sizeof(K)), size_type(1));

  static constexpr size_t vector_len = std::min(
      std::max<size_type>(SIMD_WIDTH / size_type(sizeof(K)), size_type(1)),
      entriesPerBucket);

  // buckets are searched linearly
  // keys are contiguous for SIMD compare
  // values are still here for better locality though
  std::array<K, entriesPerBucket> keys;

  template <bool Inverse, typename... Args>
  size_type findVec(size_type cur = ~0, Args... k) const {
    using key_unsigned = uint_of_size<sizeof(K)>::type;
    typedef key_unsigned key_vec
        __attribute__((ext_vector_type(vector_len), aligned(alignof(K))));
    using key_vec_ptr = const key_vec *;
    key_vec_ptr keys_arr = reinterpret_cast<key_vec_ptr>(keys.data());

    assert(entriesPerBucket % vector_len == 0);
    assert(vector_len <= 64);
    cur++;
    for (size_t i = cur / vector_len; i < entriesPerBucket / vector_len; i++) {
#if __has_feature(ext_vector_type_boolean) &&                                  \
    (defined(__x86_64__) || defined(_M_X64))
      using mask_unsigned = vec_mask_unsigned_t<key_vec>;
      auto mask = (vec_to_maskreg(keys_arr[i] ==
                                  ((key_vec)std::bit_cast<key_unsigned>(k))) |
                   ...);
      if constexpr (Inverse)
        mask = ~mask;
      mask_unsigned uns = std::bit_cast<mask_unsigned>(mask);
#else
      using mask_unsigned = uint64_t;
      auto mask =
          ((keys_arr[i] == ((key_vec)std::bit_cast<key_unsigned>(k))) | ...);

      if constexpr (Inverse)
        mask = ~mask;

      // or-reduce pow2 mask for pmovmsk type functionality
      key_vec pow2s;
      for (unsigned j = 0; j < vector_len; j++)
        pow2s[j] = 1 << j;

      mask &= pow2s;
      mask_unsigned uns = __builtin_reduce_or(mask);
#endif
      uns &= bit_mask_zeros<mask_unsigned>(cur % vector_len);
      if (uns != 0) [[likely]]
        return __builtin_ctzl(uns);
      cur = 0;
    }
    return entriesPerBucket;
  }
#else
  static constexpr size_type entriesPerBucket = 1;
  std::array<K, entriesPerBucket> keys;
#endif

  size_type getNextValid(size_type cur) const {
#if defined(__clang__) && SIMD_DENSE_MAP
    return findVec<true>(cur, DenseMapInfo<K>::getEmptyKey(),
                         DenseMapInfo<K>::getTombstoneKey());
#else
    for (size_type i = cur + 1; i < keys.size(); i++) {
      if (!DenseMapInfo<K>::isEqual(keys[i], DenseMapInfo<K>::getEmptyKey()) &&
          !DenseMapInfo<K>::isEqual(keys[i],
                                    DenseMapInfo<K>::getTombstoneKey()))
        return i;
    }
    // invalid
    return entriesPerBucket;
#endif
  }

  size_type find(const K &k, size_type cur = ~0) const {
#if defined(__clang__) && SIMD_DENSE_MAP
    return findVec<false>(cur, k);
#else
    for (size_type i = cur + 1; i < keys.size(); i++) {
      if (DenseMapInfo<K>::isEqual(keys[i], k))
        return i;
    }
    return entriesPerBucket;
#endif
  }

  size_type findEmptyOrTombstone(size_type cur = ~0) const {
#if defined(__clang__) && SIMD_DENSE_MAP
    return findVec<false>(cur, DenseMapInfo<K>::getEmptyKey(),
                          DenseMapInfo<K>::getTombstoneKey());
#else
    for (size_type i = cur + 1; i < keys.size(); i++) {
      if (DenseMapInfo<K>::isEqual(keys[i], DenseMapInfo<K>::getEmptyKey()) ||
          DenseMapInfo<K>::isEqual(keys[i], DenseMapInfo<K>::getTombstoneKey()))
        return i;
    }
    return entriesPerBucket;
#endif
  }

  void setKeysEmpty() {
    std::fill(keys.begin(), keys.end(), DenseMapInfo<K>::getEmptyKey());
  }

  DenseSetBucket() { setKeysEmpty(); }
};

namespace detail {
template <typename Bucket>
void copyDenseMapBucketValues(Bucket *buckets, Bucket *obuckets, size_t cap,
                              bool move = false) {
  using KeyT = std::remove_cvref_t<decltype(buckets->keys[0])>;
  if constexpr (requires { buckets->values(); }) {
    if constexpr (!std::is_trivially_copyable_v<
                      std::remove_cvref_t<decltype(buckets->values()[0])>>) {
      for (size_t bucketI = 0; bucketI < cap; bucketI++) {
        Bucket *bucket = &buckets[bucketI];
        Bucket *oBucket = &obuckets[bucketI];

        memcpy(bucket->keys.data(), oBucket->keys.data(), sizeof(bucket->keys));

        for (size_t i = 0; i < Bucket::entriesPerBucket; i++) {
          if (bucket->keys[i] != DenseMapInfo<KeyT>::getEmptyKey() &&
              bucket->keys[i] != DenseMapInfo<KeyT>::getTombstoneKey()) {
            if (move)
              std::construct_at(&bucket->values()[i],
                                std::move(oBucket->values()[i]));
            else
              std::construct_at(&bucket->values()[i], oBucket->values()[i]);
          }
        }
      }
      return;
    }
  }
  memcpy(reinterpret_cast<void *>(buckets), reinterpret_cast<void *>(obuckets),
         cap * sizeof(Bucket));
}
}; // namespace detail

template <typename K, typename V, typename size_type = uint32_t>
struct DenseMapBucket : public DenseSetBucket<K, size_type> {
  using Base = DenseSetBucket<K, size_type>;
  using StorageT = std::array<V, Base::entriesPerBucket>;
  InlineStorage<sizeof(StorageT), alignof(StorageT)> storage;
  auto &values() { return *(storage.template as<StorageT>()); }
  const auto &values() const { return *(storage.template as<StorageT>()); }
};

template <typename Base> class LargeSetMap : public Base {
  using Bucket = Base::bucket_type;
  Bucket *buckets;

public:
  // try to alloc buckets for 64 elements.
  static constexpr size_t initNumBuckets =
      std::max(4UL, ceil_to_pow2(64UL / Bucket::entriesPerBucket));
  Bucket *const &getBuckets() const { return buckets; }
  Bucket *&getBuckets() { return buckets; }
  void deleteArr(Bucket *buckets) {
    ::operator delete[](buckets, std::align_val_t(alignof(Bucket)));
  }

public:
  LargeSetMap() : Base(initNumBuckets, 0) {
    // asan does not support mixing of placement and regular new/delete
    buckets = (Bucket *)::operator new[](sizeof(Bucket) * initNumBuckets,
                                         std::align_val_t(alignof(Bucket)));
    std::uninitialized_default_construct_n(buckets, initNumBuckets);
  }

  LargeSetMap(const LargeSetMap &other) : Base(other.cap, 0) {
    buckets = (Bucket *)::operator new[](sizeof(Bucket) * other.cap,
                                         std::align_val_t(alignof(Bucket)));

    detail::copyDenseMapBucketValues(buckets, other.buckets, other.cap);

    this->cap = other.cap;
    this->sz = other.sz;
  }
  LargeSetMap(LargeSetMap &&other) : Base(initNumBuckets, 0) {
    this->buckets = other.buckets;
    this->cap = other.cap;
    this->sz = other.sz;

    other.buckets = nullptr;
    other.sz = 0;
    other.cap = 0;
  }
  LargeSetMap &operator=(const LargeSetMap &other) {
    if (this != &other) {
      auto *self = &this->self();
      std::destroy_at(self);
      std::construct_at(self, other.cself());
    }
    return *this;
  }
  LargeSetMap &operator=(LargeSetMap &&other) {
    if (this != &other) {
      auto *self = &this->self();
      std::destroy_at(self);
      std::construct_at(self, std::move(other.self()));
    }
    return *this;
  }
  LargeSetMap(size_t cap)
      : Base(ceil_to_pow2(round_up_div(cap * 107,
                                       size_t(Bucket::entriesPerBucket) * 100)),
             0) {
    buckets = (Bucket *)::operator new[](sizeof(Bucket) * this->cap,
                                         std::align_val_t(alignof(Bucket)));
    std::uninitialized_default_construct_n(buckets, this->cap);
  }
  template <typename T>
  LargeSetMap(Range<T> range)
    requires(std::is_same_v<typename Range<T>::iterator_category,
                            std::random_access_iterator_tag>)
      : LargeSetMap(range.size()) {
    this->insert(range);
  }
  template <typename T>
  LargeSetMap(Range<T> range)
    requires(!std::is_same_v<typename Range<T>::iterator_category,
                             std::random_access_iterator_tag>)
      : LargeSetMap() {
    this->insert(range);
  }

  ~LargeSetMap() {
    static_assert(std::is_trivially_destructible_v<Bucket>);
    ::operator delete[](buckets, std::align_val_t(alignof(Bucket)));
  }
};

template <typename Base, size_t InlineElemns> class SmallSetMap : public Base {
  using Bucket = Base::bucket_type;
  static constexpr size_t InlineBuckets = std::max(
      1ul, floor_to_pow2(InlineElemns / size_t(Bucket::entriesPerBucket)));
  Bucket *buckets;
  InlineStorageArr<Bucket, InlineBuckets> arr;

public:
  Bucket *const &getBuckets() const { return buckets; }
  Bucket *&getBuckets() { return buckets; }
  void deleteArr(Bucket *buckets) {
    if (buckets == *arr) {
      ASAN_POISON_MEMORY_REGION(*arr, sizeof(arr));
      return;
    }
    ::operator delete[](buckets, std::align_val_t(alignof(Bucket)));
  }

public:
  bool isSmall() { return buckets == *arr; }

  SmallSetMap() noexcept : Base(InlineBuckets, 0), arr() {
    std::uninitialized_default_construct_n(*arr, InlineBuckets);
    buckets = *arr;
  }
  SmallSetMap(const SmallSetMap &other) : Base(InlineBuckets, 0), arr() {
    if (other.cap > InlineBuckets) {
      buckets = (Bucket *)::operator new[](sizeof(Bucket) * other.cap,
                                           std::align_val_t(alignof(Bucket)));
    } else {
      buckets = *arr;
    }

    detail::copyDenseMapBucketValues(buckets, other.buckets, other.cap);

    this->cap = other.cap;
    this->sz = other.sz;
  }
  SmallSetMap(SmallSetMap &&other) noexcept : Base(InlineBuckets, 0), arr() {
    if (other.isSmall()) {
      buckets = *arr;
      detail::copyDenseMapBucketValues(buckets, other.buckets, other.cap, true);
    } else {
      this->buckets = other.buckets;
    }

    this->cap = other.cap;
    this->sz = other.sz;

    other.buckets = nullptr;
    other.sz = 0;
    other.cap = 0;
  }
  SmallSetMap &operator=(const SmallSetMap &other) {
    if (this != &other) {
      auto *self = &this->self();
      std::destroy_at(self);
      std::construct_at(self, other.cself());
    }
    return *this;
  }
  SmallSetMap &operator=(SmallSetMap &&other) {
    if (this != &other) {
      auto *self = &this->self();
      std::destroy_at(self);
      std::construct_at(self, std::move(other.self()));
    }
    return *this;
  }
  SmallSetMap(size_t cap)
      : Base(
            ceil_to_pow2(std::max(
                round_up_div(cap * 107, size_t(Bucket::entriesPerBucket) * 100),
                InlineBuckets)),
            0) {
    if (this->cap > InlineBuckets) {
      buckets = (Bucket *)::operator new[](sizeof(Bucket) * this->cap,
                                           std::align_val_t(alignof(Bucket)));
    } else {
      buckets = *arr;
    }
    std::uninitialized_default_construct_n(buckets, this->cap);
  }
  template <typename T>
  SmallSetMap(Range<T> range)
    requires(std::is_same_v<typename Range<T>::iterator_category,
                            std::random_access_iterator_tag>)
      : SmallSetMap(range.size()) {
    this->insert(range);
  }
  template <typename T>
  SmallSetMap(Range<T> range)
    requires(!std::is_same_v<typename Range<T>::iterator_category,
                             std::random_access_iterator_tag>)
      : SmallSetMap() {
    this->insert(range);
  }

  ~SmallSetMap() {
    if (isSmall())
      return;
    ASAN_UNPOISON_MEMORY_REGION(*arr, sizeof(arr));
    static_assert(std::is_trivially_destructible_v<Bucket>);
    ::operator delete[](buckets, std::align_val_t(alignof(Bucket)));
  }
};

template <typename K, typename V>
class DenseMap : public LargeSetMap<
                     DenseMapBase<DenseMap<K, V>, K, V, DenseMapBucket<K, V>>> {
  using Base =
      LargeSetMap<DenseMapBase<DenseMap<K, V>, K, V, DenseMapBucket<K, V>>>;
  using Base::Base;

public:
  ~DenseMap() { this->Base::clearDelete(); }
};

template <typename K, typename V,
          // fit as much as possible into 128 bytes (with 16 used by map itself)
          size_t InlineElemns = std::max(
              4UL, floor_to_pow2((64 + 48) / sizeof(DenseMapBucket<K, V>)) *
                       DenseMapBucket<K, V>::entriesPerBucket)>
class SmallDenseMap
    : public SmallSetMap<DenseMapBase<SmallDenseMap<K, V, InlineElemns>, K, V,
                                      DenseMapBucket<K, V>>,
                         InlineElemns> {
  using Base = SmallSetMap<DenseMapBase<SmallDenseMap<K, V, InlineElemns>, K, V,
                                        DenseMapBucket<K, V>>,
                           InlineElemns>;
  using Base::Base;

public:
  ~SmallDenseMap() { this->Base::clearDelete(); }
};

template <typename K>
class DenseSet
    : public LargeSetMap<DenseSetBase<DenseSet<K>, K, DenseSetBucket<K>>> {
  using Base = LargeSetMap<DenseSetBase<DenseSet<K>, K, DenseSetBucket<K>>>;
  using Base::Base;
};

template <typename K,
          // fit as much as possible into 128 bytes (with 16 used by set itself)
          size_t InlineElemns = std::max(
              4UL, floor_to_pow2((64 + 48) / sizeof(DenseSetBucket<K>)) *
                       DenseSetBucket<K>::entriesPerBucket)>
class SmallDenseSet
    : public SmallSetMap<
          DenseSetBase<SmallDenseSet<K, InlineElemns>, K, DenseSetBucket<K>>,
          InlineElemns> {
  using Base = SmallSetMap<
      DenseSetBase<SmallDenseSet<K, InlineElemns>, K, DenseSetBucket<K>>,
      InlineElemns>;
  using Base::Base;
};
