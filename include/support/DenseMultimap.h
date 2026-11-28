#pragma once
#include "support/DenseMap.h"
#include <memory>

template <typename Bucket, typename K, typename V,
          typename size_type = uint32_t>
struct DenseMultimapIterator
    : public DenseMapIterator<Bucket, K, V, size_type> {
  using Base = DenseMapIterator<Bucket, K, V>;
  using Base::Base;

  size_type probeOffset = 0;
  DenseMultimapIterator(Bucket *bucket, size_type rem, size_type idx,
                        size_type offs)
      : Base(bucket, rem, idx, offs), probeOffset(offs) {}

  DenseMultimapIterator(Base base) : Base(base) {}
  explicit DenseMultimapIterator(
      const DenseMultimapIterator<const Bucket, K, const V> &o, Bucket *buckets)
      : DenseMultimapIterator(buckets + (o.bucket - buckets), o.rem, o.idx,
                              o.probeOffset) {}
  template <typename Bucket2 = Bucket,
            typename = std::enable_if_t<std::is_const_v<Bucket2>>>
  explicit DenseMultimapIterator(
      const DenseMultimapIterator<std::remove_const_t<Bucket2>, K,
                                  std::remove_const_t<V>> &o)
      : DenseMultimapIterator(o.bucket, o.rem, o.idx, o.probeOffset) {}
};

template <typename Derived, typename K, typename V, typename Bucket>
class DenseMultimapBase
    : public DenseMapBase<Derived, K, V, Bucket,
                          DenseMultimapIterator<Bucket, K, V>,
                          DenseMultimapIterator<const Bucket, K, const V>> {
  using Base =
      DenseMapBase<Derived, K, V, Bucket, DenseMultimapIterator<Bucket, K, V>,
                   DenseMultimapIterator<const Bucket, K, const V>>;
  using size_type = Base::size_type;

public:
  using iterator = Base::iterator;
  using const_iterator = Base::const_iterator;

protected:
  using Base::cap;
  using Base::getBuckets;
  using Base::self;
  using Base::sz;

  bool growIfOversized() {
    return this->DenseSetMapBase<
        Derived, K, Bucket, DenseMultimapIterator<Bucket, K, V>,
        DenseMultimapIterator<const Bucket, K, const V>>::
        growIfOversized([&](Bucket *bucket, size_type j) {
          insert(std::move(bucket->keys[j]), std::move(bucket->values()[j]));
          std::destroy_at(&bucket->values()[j]);
        });
  }

  auto findNextImpl(const_iterator prev) const {
    auto k = prev.key();
    assert(!DenseMapInfo<K>::isEqual(k, DenseMapInfo<K>::getEmptyKey()) &&
           !DenseMapInfo<K>::isEqual(k, DenseMapInfo<K>::getTombstoneKey()));

    size_type bucketIndex = prev.bucket - getBuckets();
    size_type startBucketIndex = bucketIndex;
    size_type offset = prev.probeOffset;
    size_type start = prev.idx;

    bool sawTombstone = false;
    size_type seenTombstoneIdx;
    size_type seenTombstoneBucket;

    assert(offset != 0 && "cannot find next on this iterator");

    while (true) {
      if (auto entryIndex = getBuckets()[bucketIndex].find(k, start);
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
      if (auto emptyIndex = getBuckets()[bucketIndex].find(
              DenseMapInfo<K>::getEmptyKey(), start);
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
      start = ~0;
      if (bucketIndex == startBucketIndex) [[unlikely]]
        break;
    }
    assert(sawTombstone && "hash map full?");
    return std::make_pair(false, const_iterator{&getBuckets()[bucketIndex],
                                                cap - seenTombstoneBucket,
                                                seenTombstoneIdx, offset});
  }

public:
  using Base::begin;
  using Base::contains;
  using Base::end;
  using Base::find;

  iterator insertOrAssign(const K &k, V &&v) = delete;
  iterator insertOrAssign(const K &k, const V &v) = delete;
  template <std::invocable T> auto findOrInsert(const K &k, T &&func) = delete;
  auto findOrInsert(const K &k, const V &&newVal) = delete;
  auto findOrInsert(const K &k, const V &newVal) = delete;
  V &operator[](const K &k) = delete;

  iterator insert(const K &k, V &&v) {
    growIfOversized();
    auto iter = Base::findEmptyImpl(k, false);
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

  const_iterator find_next(const_iterator prev) const {
    auto [found, it] = findNextImpl(prev);
    if (!found)
      return end();
    return it;
  }
  iterator find_next(iterator prev) {
    return iterator(find_next(const_iterator(prev)), getBuckets());
  }

  using Base::clear;

protected:
  using Base::clearDelete;

  DenseMultimapBase(size_type cap, size_type sz) : Base(cap, sz) {}
};

template <typename K, typename V>
class DenseMultimap
    : public LargeSetMap<
          DenseMultimapBase<DenseMultimap<K, V>, K, V, DenseMapBucket<K, V>>> {
  using Base = LargeSetMap<
      DenseMultimapBase<DenseMultimap<K, V>, K, V, DenseMapBucket<K, V>>>;
  using Base::Base;

public:
  DenseMultimap() = default;
  DenseMultimap(const DenseMultimap &) = default;
  DenseMultimap(DenseMultimap &&) = default;
  DenseMultimap &operator=(const DenseMultimap &) = default;
  DenseMultimap &operator=(DenseMultimap &&) = default;
  ~DenseMultimap() { this->Base::clearDelete(); }
};
