#pragma once

#include "dyno/Obj.h"
#include "support/Bits.h"
#include "support/DynBitSet.h"
#include "support/Ranges.h"
#include "support/SmallVec.h"
#include "support/TempBind.h"
#include <cassert>
#include <concepts>
#include <cstdint>
#include <cstring>
#include <memory>
#include <new>
#include <type_traits>

namespace dyno {

template <typename T>
using ArenaWordT =
    std::conditional_t<alignof(T) <= alignof(uint32_t), uint32_t, uint64_t>;

template <typename T, typename WordT = ArenaWordT<T>> class ArenaObjStore;

template <typename T, typename WordT = ArenaWordT<T>>
class ArenaObjRef : public ObjRef<T> {
public:
  using StoreT = ArenaObjStore<T, WordT>;
  using ObjRef<T>::ObjRef;

  constexpr ArenaObjRef() = default;
  constexpr ArenaObjRef(ObjRef<T> ref) : ObjRef<T>(ref) {}
  constexpr ArenaObjRef(FatObjRef<T> ref) : ObjRef<T>(ref.thin()) {}

  T *getPtr() const { return StoreT::active().getPtr(*this); }
  T &operator*() const { return *getPtr(); }
  T *operator->() const { return getPtr(); }

  operator FatObjRef<T>() const {
    if (!*this)
      return nullref;
    return FatObjRef<T>{*this, getPtr()};
  }
  operator FatDynObjRef<>() const {
    return static_cast<FatDynObjRef<>>(FatObjRef<T>{*this});
  }
};

template <typename T, typename WordT> class ArenaObjStore {
  static_assert(std::is_unsigned_v<WordT>);
  static_assert(alignof(T) <= alignof(WordT));
  static_assert(std::is_trivially_copyable_v<T>);

  using Traits = ObjTraits<T>;
  using FatRefT = Traits::FatRefT;
  using ValidSetT = UnsizedBitSet<Vec<uint64_t>>;

  static inline thread_local ArenaObjStore *activeStore = nullptr;

  Vec<WordT> words;
  ValidSetT valid;
  size_t numGarbageWords = 0;
  ArenaObjStore *outerStore = nullptr;
  unsigned bindDepth = 0;

  static size_t getNumAllocWords(size_t numBytes) {
    return round_up_div(numBytes, sizeof(WordT));
  }

  static size_t getNumAllocWords(T &obj) {
    if constexpr (TrailingObj<T>)
      return getNumAllocWords(obj.getAllocSize());
    else
      return getNumAllocWords(sizeof(T));
  }

  static ObjRef<T> makeRef(size_t offset) {
    return ObjRef<T>{ObjID(ObjID::num_t(offset))};
  }

  T *getRawPtr(ObjRef<T> ref) {
    return reinterpret_cast<T *>(words.begin() + ref.getObjID().num);
  }

  ObjRef<T> allocate(size_t numBytes) {
    size_t offset = words.size();
    size_t newSize = offset + getNumAllocWords(numBytes);
    assert(newSize < ObjID::invalid().num && "ArenaObjStore exhausted");
    words.resize(newSize);
    valid.ensureSymbsExp(newSize);
    valid.set(offset);
    return makeRef(offset);
  }

  auto objs() {
    return Range{valid.raw()}.set_bits().tf(
        [](size_t offset) { return FatRefT{makeRef(offset)}; });
  }

public:
  using value_type = T;
  using word_type = WordT;
  static constexpr DialectType ty{Traits::ty};

  using Scope = RAIIToken<ArenaObjStore>;

  [[nodiscard]] Scope bind() {
    if (bindDepth++ == 0) {
      outerStore = activeStore;
      activeStore = this;
    }
    assert(activeStore == this && "ArenaObjStore bound below another store");
    return Scope{*this};
  }

  void unbind() {
    assert(activeStore == this && bindDepth && "Unbalanced ArenaObjStore bind");
    if (--bindDepth)
      return;
    activeStore = outerStore;
    outerStore = nullptr;
  }

  static ArenaObjStore &active() {
    assert(activeStore && "No ArenaObjStore bound");
    return *activeStore;
  }

  ArenaObjStore() {}
  ArenaObjStore(const ArenaObjStore &) = delete;
  ArenaObjStore(ArenaObjStore &&) = default;
  ArenaObjStore &operator=(const ArenaObjStore &) = delete;
  ArenaObjStore &operator=(ArenaObjStore &&) = default;

  template <typename... Args>
  FatRefT create(Args &&...args)
    requires(!TrailingObj<T>)
  {
    ObjRef<T> ref = allocate(sizeof(T));
    std::construct_at(getRawPtr(ref), ref, std::forward<Args>(args)...);
    return FatRefT{ref};
  }

  template <typename... Args>
  FatRefT create(size_t sz, Args &&...args)
    requires TrailingObj<T>
  {
    ObjRef<T> ref = allocate(T::getAllocSize(sz));
    std::construct_at(getRawPtr(ref), ref, sz, std::forward<Args>(args)...);
    return FatRefT{ref};
  }

  void destroy(FatRefT ref) {
    numGarbageWords += getNumAllocWords(*getPtr(ref));
    valid.clear(ref.getObjID());
  }

  bool exists(ObjRef<T> ref) const {
    ObjID id = ref.getObjID();
    return id < words.size() && valid.get(id);
  }

  T *getPtr(ObjRef<T> ref) {
    assert(exists(ref) && "Invalid ArenaObjStore ref");
    return std::launder(getRawPtr(ref));
  }

  T &operator[](ObjRef<T> ref) { return *getPtr(ref); }

  FatRefT resolve(ObjRef<T> ref) { return FatRefT{ref}; }

  void compact(std::invocable<ObjRef<T>, FatRefT> auto &&onMove) {
    ValidSetT oldValid = std::move(valid);
    valid = ValidSetT{};
    valid.ensureSymbsExp(words.size() - numGarbageWords);
    size_t dst = 0;
    for (size_t src : Range{oldValid.raw()}.set_bits()) {
      ObjRef<T> oldRef = makeRef(src);
      size_t numWords = getNumAllocWords(*std::launder(getRawPtr(oldRef)));
      std::memmove(words.begin() + dst, words.begin() + src,
                   numWords * sizeof(WordT));
      valid.set(dst);
      FatRefT newRef{makeRef(dst)};
      dst += numWords;
      onMove(oldRef, newRef);
    }
    words.downsize(dst);
    numGarbageWords = 0;
  }

  void reserve(size_t numWords) { words.reserve(numWords); }

  size_t getNumWords() const { return words.size(); }
  size_t getNumGarbageWords() const { return numGarbageWords; }
  ObjID::num_t numIDs() const { return words.size(); }

  auto begin() { return objs().begin(); }
  auto end() { return objs().end(); }

  void reset() {
    words.clear();
    valid.clear();
    numGarbageWords = 0;
  }
};

} // namespace dyno
