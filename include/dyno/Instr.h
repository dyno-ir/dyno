#pragma once

#include "dyno/IDImpl.h"
#include "dyno/IDs.h"
#include "dyno/Obj.h"
#include "dyno/Opcode.h"
#include "dyno/Type.h"
#include "support/Bits.h"
#include "support/DenseMap.h"
#include "support/DenseMapInfo.h"
#include "support/RTTI.h"
#include "support/SmallVec.h"
#include "support/TwoLevelSet.h"
#include "support/Utility.h"
#include <cassert>
#include <compare>
#include <cstdint>
#include <dyno/Interface.h>
#include <dyno/Obj.h>
#include <functional>
#include <iterator>
#include <limits>
#include <support/InlineStorage.h>
#include <support/Ranges.h>
#include <type_traits>
#include <utility>

namespace dyno {

class Instr;
class Operand;
class InstrRef;
class OperandRef;
class InstrDefUse;
class InstrBuilder;
template <IsFatDynObjRef T> class MutInstr;

class Operand : public ByValueRTTIUtilMixin<Operand>, ByValueRTTITag2 {
  friend class Instr;
  friend class InstrRef;
  friend class OperandRef;
  friend class InstrBuilder;
  friend class InstrDefUse;
  friend class GenericOperand;

  DynObjRef ref;
  InlineStorage<sizeof(void *)> custom;
  template <typename T = void> FatDynObjRef<T> customFat() const {
    auto ptr = custom.as<T *>();
    return {ref, *ptr};
  }
  Operand() = default;

public:
  static inline bool isDefUseOperand(DynObjRef ref) {
    return ref.getTyID() & bit_mask_msb<TyID::num_t>();
  }
  Operand(const Operand &) = delete;
  Operand(Operand &&) = delete;
  Operand &operator=(const Operand &) = delete;
  Operand &operator=(Operand &&) = delete;

  template <typename T = void> FatDynObjRef<T> fat() const {
    auto f = customFat<T>();
    if (isDefUseOperand(ref))
      f.clearCustom();
    return f;
  }
  DynObjRef thin() const {
    auto f = ref;
    if (isDefUseOperand(ref))
      f.clearCustom();
    return f;
  }

private:
  template <typename T> void emplace(FatDynObjRef<T> newRef) {
    ref = newRef;
    InlineStorageRef<T *>{custom}.emplace(newRef.getPtr());
  }

  template <typename T> void emplace(FatObjRef<T> newRef) {
    ref = newRef;
    InlineStorageRef<T *>{custom}.emplace(newRef.getPtr());
  }

  void emplace(DynObjRef newRef) {
    assert(!isDefUseOperand(newRef));
    ref = newRef;
  }

public:
  void *ptr() { return *custom.as<void *>(); }

  void destroy();

  // we need this so is_impl functions can take this as an arg (todo: in
  // OperandRef)
  operator FatDynObjRef<>() const { return fat(); }
  // for as<>
  template <typename T> explicit operator T() const {
    return static_cast<T>(fat());
  }
};
static_assert(sizeof(Operand) == 16);

class Instr : public TrailingObjArr<Instr, Operand> {
  friend class TrailingObjArr;
  friend class InstrRef;
  friend class OperandRef;
  friend class InstrBuilder;
  template <IsFatDynObjRef T> friend class MutInstr;

  OpcodeID opc;
  DialectID dialect;
  uint8_t _unused; // num extra operands/storage
  uint16_t numOperands;
  uint16_t numDefs;

protected:
  InlineStorage<8> customStorage;

public:
  using iterator = Operand *;

  Instr(DynObjRef, uint16_t numOperands, DialectID dialect, OpcodeID opc)
      : opc(opc), dialect(dialect), numOperands(numOperands) {}
  Instr(DynObjRef, uint16_t numOperands, DialectOpcode opc)
      : opc(opc.opc), dialect(opc.dialect), numOperands(numOperands) {}

  Instr(const Instr &) = delete;
  Instr(Instr &&) = delete;
  Instr &operator=(const Instr &) = delete;
  Instr &operator=(Instr &&) = delete;

  ~Instr() = default;

  Instr(Instr &&old, size_t numOperands)
      : opc(old.opc), dialect(old.dialect), _unused(old._unused),
        numOperands(numOperands), numDefs(old.numDefs),
        customStorage(old.customStorage) {
    assert(numOperands < 0x10000);
  }

private:
  iterator begin() { return trailing(); }
  iterator end() { return trailing() + numOperands; }

  iterator def_begin() { return trailing(); }
  iterator def_end() { return trailing() + numDefs; }
  iterator other_begin() { return trailing() + numDefs; }
  iterator other_end() { return trailing() + numOperands; }

  Operand &operand(unsigned n) {
    assert(n < numOperands);
    return *(begin() + n);
  }

  size_t getNumTrailing() { return numOperands; }
};
static_assert(sizeof(Instr) == 16);
static_assert(TrailingObj<Instr>);

class OperandRef {
  friend class InstrBuilder;
  friend class InstrDefUse;
  FatObjRef<Instr> instrRef;

  // should only be called on OperandRefs in InstrDefUse's SmallVec.
  void setLinkIdx(uint32_t idx);
  uint32_t getLinkIdx();

public:
  using iterator_category = std::random_access_iterator_tag;
  using value_type = Operand;
  using difference_type = int;
  using pointer = value_type *;
  using reference = value_type &;

  explicit OperandRef(FatDynObjRef<Instr> instrRef) : instrRef(instrRef) {}
  OperandRef(FatObjRef<Instr> instrRef, unsigned opNum) : instrRef(instrRef) {
    this->instrRef.setCustom(opNum);
  }

  InstrRef instr() const;

  unsigned getNum() const { return instrRef.getCustom(); }

  bool isDef() const { return instrRef.getCustom() < instrRef->numDefs; }

  DynObjRef getRef() const { return (*this)->ref; }

  bool hasDefUse() { return Operand::isDefUseOperand(getRef()); }

  InstrDefUse &defUse() {
    assert(hasDefUse());
    return *(*this)->customFat<InstrDefUse>();
  }

  OperandRef &operator++() { return (*this) += 1; }

  OperandRef operator++(int) {
    auto tmp(*this);
    ++(*this);
    return tmp;
  }

  OperandRef &operator--() { return (*this) -= 1; }

  OperandRef operator--(int) {
    auto tmp(*this);
    --(*this);
    return tmp;
  }

  OperandRef &operator+=(int i) {
    uint16_t newVal = instrRef.getCustom() + i;
    // allow two extra so that other_begin() + 1 is valid even without others.
    assert(newVal < instrRef->numOperands + 2 && "out of bounds");
    instrRef.setCustom(newVal);
    return *this;
  }
  OperandRef &operator-=(int i) { return (*this) += -i; }
  friend OperandRef operator+(const OperandRef &lhs, int rhs) {
    OperandRef tmp{lhs};
    tmp += rhs;
    return tmp;
  }
  friend OperandRef operator+(int lhs, const OperandRef &rhs) {
    OperandRef tmp{rhs};
    tmp += lhs;
    return tmp;
  }
  friend int operator-(const OperandRef &lhs, const OperandRef &rhs) {
    return lhs.instrRef.getCustom() - rhs.instrRef.getCustom();
  }
  friend OperandRef operator-(const OperandRef &lhs, int rhs) {
    return lhs + (-rhs);
  }

  friend bool operator==(const OperandRef &a, const OperandRef &b) {
    return a.instrRef == b.instrRef;
  }

  friend std::strong_ordering operator<=>(const OperandRef &lhs,
                                          const OperandRef &rhs) {
    return lhs.instrRef.getCustom() <=> rhs.instrRef.getCustom();
  }

  Operand &operator*() const { return instrRef->operand(getNum()); }
  Operand *operator->() const { return &instrRef->operand(getNum()); }
  Operand &operator[](int index) const { return *((*this) + index); }
  explicit operator Operand &() const { return instrRef->operand(getNum()); }

  template <typename T> T as() const { return (*this)->as<T>(); }
  template <typename T> T dyn_as() const { return (*this)->dyn_as<T>(); }
  template <typename T> bool is() const { return (*this)->is<T>(); }

  template <typename T> void replace(FatObjRef<T> newRef) const {
    return replace(newRef.template as<FatDynObjRef<>>());
  }
  template <typename T> void replace(FatDynObjRef<T> newRef) const;

  void destroy();

private:
  void addToDefUse() const;
};
class InstrRef : public FatObjRef<Instr> {
  friend class InstrDefUse;

public:
  using FatObjRef<Instr>::FatObjRef;
  constexpr InstrRef(FatObjRef<Instr> instrRef) : FatObjRef<Instr>(instrRef) {}
  constexpr static size_t max_operands =
      (size_t)std::numeric_limits<decltype(custom)>::max() + 1ull;
  constexpr static size_t max_defs = max_operands;
  constexpr static size_t max_others = max_operands;

  class iterator {
    OperandRef ref;

  public:
    using iterator_category = std::random_access_iterator_tag;
    using value_type = OperandRef;
    using difference_type = int;
    using pointer = value_type *;
    using reference = value_type &;

    iterator() : ref(FatObjRef<Instr>{}) {}
    iterator(OperandRef ref) : ref(ref) {}

    iterator &operator++() {
      ++ref;
      return *this;
    }

    iterator operator++(int) {
      auto tmp(*this);
      ++(*this);
      return tmp;
    }

    iterator &operator--() {
      --ref;
      return *this;
    }

    iterator operator--(int) {
      auto tmp(*this);
      --(*this);
      return tmp;
    }

    iterator &operator+=(int i) {
      ref += i;
      return *this;
    }
    iterator &operator-=(int i) {
      ref -= i;
      return *this;
    }
    friend iterator operator+(const iterator &lhs, int rhs) {
      auto tmp{lhs};
      tmp += rhs;
      return tmp;
    }
    friend iterator operator+(int lhs, const iterator &rhs) {
      auto tmp{rhs};
      tmp -= lhs;
      return tmp;
    }
    friend int operator-(const iterator &lhs, const iterator &rhs) {
      return lhs.ref - rhs.ref;
    }
    friend iterator operator-(const iterator &lhs, int rhs) {
      return lhs.ref - rhs;
    }

    friend bool operator==(const iterator &a, const iterator &b) {
      return a.ref == b.ref;
    }

    friend std::strong_ordering operator<=>(const iterator &lhs,
                                            const iterator &rhs) {
      return lhs.ref <=> rhs.ref;
    }

    OperandRef operator*() const { return ref; }
    OperandRef *operator->() { return &ref; }
    OperandRef operator[](int index) const { return *((*this) + index); }
  };
  static_assert(std::random_access_iterator<iterator>);

  iterator begin() { return OperandRef{*this, 0}; }
  iterator end() { return OperandRef{*this, (*this)->numOperands}; }
  iterator def_begin() { return begin(); }
  iterator def_end() { return other_begin(); }
  iterator other_begin() { return OperandRef{*this, (*this)->numDefs}; }
  iterator other_end() { return end(); }

  OperandRef operand(unsigned n) const {
    assert(n < getNumOperands());
    return OperandRef{*this, n};
  }

  OperandRef def(unsigned n = 0) const {
    assert(n < getNumDefs());
    return OperandRef{*this, n};
  }

  OperandRef other(unsigned n) const {
    assert(n < getNumOthers());
    return OperandRef{*this, getNumDefs() + n};
  }

  DialectID getDialect() const { return (*this)->dialect; }
  OpcodeID getOpcode() const { return (*this)->opc; }
  DialectOpcode getDialectOpcode() const {
    return DialectOpcode{(*this)->dialect, (*this)->opc};
  }
  DialectID getDialectID() = delete;

  unsigned getNumOperands() const { return (*this)->numOperands; }
  unsigned getNumDefs() const { return (*this)->numDefs; }
  unsigned getNumOthers() const {
    return (*this)->numOperands - (*this)->numDefs;
  }

  Range<iterator> defs() { return {def_begin(), def_end()}; }
  Range<iterator> others() { return {other_begin(), other_end()}; }

  template <IsDialectOpcode... Ts> bool isOpc(Ts... opcs) const {
    return getDialectOpcode().is(opcs...);
  }

  auto &customStorage() { return ptr->customStorage; }
  void clearCustomStorage() {
    InlineStorageRef<uint64_t>{this->customStorage()}.emplace(0);
  }
  InstrRef dyn_as_opc(DialectOpcode opc) {
    if (this->getDialectOpcode() == opc)
      return *this;
    return nullref;
  }
  // hack before we can do this properly
  void destroyOperands() {
    for (auto op : *this) {
      op.destroy();
    }
  }
  void destroyOthers() {
    for (auto op : Range{other_begin(), other_end()}) {
      op.destroy();
    }
  }
};

template <typename T>
concept IsInstrRef = requires(T ref) {
  // todo: more specific
  ref.begin();
  ref.end();
  ref.def_begin();
  ref.def_end();
  ref.other_begin();
  ref.other_end();
  ref.defs();
  ref.others();
  ref.getDialectOpcode();
};

template <typename T>
concept IsThinOperandRef = requires(T ref) { ref->thin(); };
template <typename T>
concept IsFatOperandRef = IsThinOperandRef<T> && requires(T ref) {
  ref->template as<FatDynObjRef<>>();
};

// #define INSERT_ERASE_HOOK

class InstrDefUse {
  friend class Operand;
  friend class OperandRef;

  using insert_hook_t = bool (*)(InstrDefUse *, OperandRef);
  using erase_hook_t = bool (*)(InstrDefUse *, uint32_t);

  uint16_t numDefs = 0;
  SmallVec<OperandRef, 4> refs;
#ifdef INSERT_ERASE_HOOK
  // could move existence into a bit field, and store these after InstrDefUse
  // in the parent object.
  insert_hook_t insertHook = nullptr;
  erase_hook_t eraseHook = nullptr;
#endif

public:
  InstrDefUse() = default;
  InstrDefUse(const InstrDefUse &) = delete;
  InstrDefUse(InstrDefUse &&) = delete;
  InstrDefUse &operator=(const InstrDefUse &) = delete;
  InstrDefUse &operator=(InstrDefUse &&) = delete;

  using operand_t = Operand;
  using operand_ref_t = OperandRef;
  using iterator = const OperandRef *;

  unsigned getNumDefsAndUses() const { return refs.size(); }
  unsigned getNumDefs() const { return numDefs; }
  unsigned getNumUses() const { return refs.size() - numDefs; }

  const OperandRef &getDef() {
    assert(numDefs != 0);
    assert(numDefs <= 1);
    return *def_begin();
  }

  bool hasSingleDef() const { return numDefs == 1; }

  iterator getSingleDef() {
    if (!hasSingleDef())
      return nullptr;
    return def_begin();
  }

  bool hasSingleUse() const { return getNumUses() == 1; }

  iterator getSingleUse() {
    if (!hasSingleUse())
      return nullptr;
    return use_begin();
  }

  iterator getDef(unsigned n) {
    assert(n < numDefs);
    return def_begin() + n;
  }
  iterator getUse(unsigned n) {
    assert(n + numDefs < refs.size());
    return use_begin() + n;
  }

  iterator begin() { return refs.begin(); }
  iterator end() { return refs.end(); }

  iterator def_begin() { return refs.begin(); }
  iterator def_end() { return def_begin() + numDefs; }
  iterator use_begin() { return def_end(); }
  iterator use_end() { return end(); }

  Range<iterator> defs() { return {def_begin(), def_end()}; }
  Range<iterator> uses() { return {use_begin(), use_end()}; }

  template <std::invocable<OperandRef> Callback>
  void replaceAllUsesWith(FatDynObjRef<> newRef, Callback &&func) {
    if (Operand::isDefUseOperand(newRef)) {
      auto &other = *reinterpret_cast<InstrDefUse *>(newRef.getPtr());
      assert(&other != this);
      for (OperandRef use : uses()) {
        func(use);
        use->emplace(newRef);
        other.insertUse(use);
      }
    } else {
      for (OperandRef use : uses()) {
        func(use);
        use->emplace(newRef);
      }
    }
    refs.downsize(numDefs);
  }

  template <typename Callback>
  void replaceAllUsesWithRaw(FatDynObjRef<> newRef, Callback &&func) {
    if (Operand::isDefUseOperand(newRef)) {
      auto &other = *reinterpret_cast<InstrDefUse *>(newRef.getPtr());
      assert(&other != this);
      for (OperandRef use : uses()) {
        func(use, [&]() {
          use->emplace(newRef);
          other.insertUse(use);
        });
      }
    } else {
      for (OperandRef use : uses()) {
        func(use, [&]() { use->emplace(newRef); });
      }
    }
    refs.downsize(numDefs);
  }

  void replaceAllUsesWith(FatDynObjRef<> newRef) {
    return replaceAllUsesWith(newRef, [](OperandRef) {});
  }

#ifdef INSERT_ERASE_HOOK
  void setInsertHook(insert_hook_t insertHook) {
    this->insertHook = insertHook;
  }
  void setEraseHook(erase_hook_t eraseHook) { this->eraseHook = eraseHook; }
#endif

  void manual_move(unsigned from, unsigned to) {
    if (to == from)
      return;
    assert(to <= refs.size());
    assert(from < refs.size());
    if (to == refs.size()) {
      refs.emplace_back(std::move(refs[from]));
    } else {
      refs[to] = std::move(refs[from]);
    }
    refs[to].setLinkIdx(to);
  }

  void manual_insert(unsigned idx, OperandRef opRef) {
    assert(idx <= refs.size());
    if (idx == refs.size()) {
      refs.emplace_back(opRef);
    } else {
      refs[idx] = opRef;
    }
    refs[idx].setLinkIdx(idx);
  }

  void manual_pop_back() {
    refs.back().setLinkIdx(0);
    refs.pop_back();
  }

private:
  void insert(OperandRef opRef) {
    assert(opRef.hasDefUse());
    assert(!opRef->ref.isCustom());
#ifdef INSERT_ERASE_HOOK
    if (insertHook) [[unlikely]] {
      if (insertHook(this, opRef)) {
        if (opRef.isDef())
          numDefs++;
        return;
      }
    }
#endif
    unsigned pos;
    if (opRef.isDef()) [[unlikely]] {
      pos = numDefs++;
      auto it = refs.begin() + pos;
      if (it != refs.end()) {
        (*it).setLinkIdx(refs.size());
      }
      refs.insert_unordered(it, opRef);
    } else {
      pos = refs.size();
      refs.emplace_back(opRef);
    }
    opRef.setLinkIdx(pos);
  }

  void insertUse(OperandRef opRef) {
    assert(opRef.hasDefUse());
    assert(!opRef->ref.isCustom());
#ifdef INSERT_ERASE_HOOK
    if (insertHook) [[unlikely]] {
      if (insertHook(this, opRef)) {
        return;
      }
    }
#endif
    unsigned pos = refs.size();
    refs.emplace_back(opRef);
    opRef.setLinkIdx(pos);
  }

  void erase(OperandRef ref) {
    unsigned pos = ref.getLinkIdx();
    assert(pos < refs.size());
    assert(refs.size() > 0);
#ifdef INSERT_ERASE_HOOK
    if (eraseHook) [[unlikely]] {
      bool isDef = refs[pos].isDef();
      if (eraseHook(this, pos)) {
        if (isDef)
          numDefs--;
        return;
      }
    }
#endif
    if (refs[pos].isDef()) {
      if (numDefs > 1 && pos != numDefs - 1U) {
        refs[pos] = std::move(refs[numDefs - 1]);
        refs[pos].setLinkIdx(pos);
        pos = numDefs - 1;
      }
      --numDefs;
    }
    auto it = refs.begin() + pos;
    if (it == refs.end() - 1) {
      refs.back().setLinkIdx(0);
    } else {
      refs.back().setLinkIdx(pos);
    }
    refs.erase_unordered(it);
  }
};

inline InstrRef OperandRef::instr() const {
  InstrRef tmp{instrRef};
  tmp.clearCustom();
  return tmp;
}

template <> struct ObjTraits<Instr> {
  // static constexpr DialectID dialect{DIALECT_CORE};
  // static constexpr TyID ty{CORE_INSTR};
  static constexpr DialectType ty{CORE_INSTR};
  using FatRefT = InstrRef;
  using RefT = ObjRef<Instr>;
};

class InstrBuilder {
  OperandRef op;

public:
  InstrBuilder(const InstrBuilder &) = delete;
  InstrBuilder &operator=(const InstrBuilder &) = delete;

  InstrBuilder(InstrBuilder &&other) noexcept : op(other.op) {
    other.op = *other.instr().end();
  };
  InstrBuilder &operator=(InstrBuilder &&other) noexcept {
    this->op = other.op;
    other.op = *other.instr().end();
    return *this;
  };

  InstrBuilder(InstrRef instr) : op(instr, 0) {
    instr->numDefs = instr->numOperands;
  }

  ~InstrBuilder() {
    assert(op.getNum() == op.instr()->numOperands &&
           "InstrBuilder did not initialize all operands");
  }

  template <typename T, typename... Args> InstrBuilder &add(Args &&...args) {
    using RefT = ObjTraits<T>::FatRefT;
    addRef(RefT(std::forward<Args>(args)...));
    return *this;
  }

  InstrBuilder &other() {
    op.instr()->numDefs = op.getNum();
    return *this;
  }

  /*template <typename RefT>
  InstrBuilder &addRef(RefT ref)
    requires(IsAnyObjRef<RefT>)
  {
    op->emplace(ref);
    if (op.hasDefUse()) {
      op.addToDefUse();
    }
    ++op;
    return *this;
  }*/
  InstrBuilder &addRef(FatDynObjRef<> ref) {
    new (&*op) Operand{};
    op->emplace(ref);
    if (op.hasDefUse()) {
      op.addToDefUse();
    }
    ++op;
    return *this;
  }

  template <typename T> InstrBuilder &addRefs(T range) {
    for (auto elem : range)
      addRef(elem);
    return *this;
  }

  InstrRef instr() const { return op.instr(); }
};

template <> struct InterfaceTraits<OpcodeInfo> {
  static const ArrayRef<OpcodeInfo>
  dispatch1(InstrRef ref, ArrayRef<OpcodeInfo> *interfaces) {
    return interfaces[ref.getDialect()];
  }
  static const OpcodeInfo &dispatch2(InstrRef ref,
                                     ArrayRef<OpcodeInfo> interface) {
    return interface[ref.getOpcode()];
  }
};

template <typename Base, auto... Opc> class OpcodeInstrRef : public Base {
public:
  using Base::Base;
  static bool is_impl(FatObjRef<Instr> ref) {
    return InstrRef{ref}.isOpc(Opc...);
  }
  static bool is_impl(FatDynObjRef<> ref) {
    if (auto instr = ref.dyn_as<InstrRef>())
      return is_impl(instr);
    return false;
  }
};

template <typename Base, unsigned NumCategories, auto ClassifierF>
class CategoricalDefUse : public Base {
public:
  using classifier_func_t = unsigned (*)(typename Base::operand_ref_t);
  std::array<uint32_t, NumCategories> catBounds = {};
  CategoricalDefUse() {
    this->setEraseHook(erase);
    this->setInsertHook(insert);
  }
  static unsigned
  classifyIdx(CategoricalDefUse<Base, NumCategories, ClassifierF> *self,
              unsigned idx) {
    // i bet this is faster than binary search
    for (size_t i = 0; i < NumCategories; i++)
      if (self->catBounds[i] > idx)
        return i;
    dyno_unreachable("not classified");
  }
  static unsigned classifyIdxBinSearch(
      CategoricalDefUse<Base, NumCategories, ClassifierF> *self, unsigned idx) {
    size_t lb = 0;
    size_t ub = NumCategories - 1;

    while (true) {
      size_t center = lb + (ub - lb) / 2;

      size_t lower = (center == 0) ? 0 : self->catBounds[center - 1];
      size_t upper = self->catBounds[center];

      if (idx < lower)
        ub = center;
      else if (idx >= upper)
        lb = center + 1;
      else
        return center;
    }
  }

  static bool insert(Base *base, Base::operand_ref_t ref) {

    auto self =
        static_cast<CategoricalDefUse<Base, NumCategories, ClassifierF> *>(
            base);

    unsigned useClassID = ClassifierF(ref);
    // O(#categories) insertion, keeps inter-category order but not intra (base
    // case of this for use+def is implemented in instrDefUse)
    for (unsigned id = NumCategories - 1; id != useClassID; id--) {
      base->manual_move(self->catBounds[id - 1], self->catBounds[id]);
      self->catBounds[id]++;
    }
    base->manual_insert(self->catBounds[useClassID]++, ref);
    return true;
  }
  static bool erase(Base *base, DynObjRef ref) {

    auto self =
        static_cast<CategoricalDefUse<Base, NumCategories, ClassifierF> *>(
            base);

    unsigned useClassID = classifyIdx(self, ref.getCustom());
    // move last ref in same category into slot we're freeing
    base->manual_move(self->catBounds[useClassID] - 1, ref.getCustom());
    for (unsigned id = useClassID; id < NumCategories - 1; id++) {
      // move last of next category into last of current category (now first of
      // next category)
      base->manual_move(self->catBounds[id + 1] - 1, self->catBounds[id] - 1);
      self->catBounds[id]--;
    }

    base->manual_pop_back();
    self->catBounds[NumCategories - 1]--;
    return true;
  }

  auto usesOfCategory(unsigned uc) {
    return Range{this->begin() + ((uc == 0) ? 0 : catBounds[uc - 1]),
                 this->begin() + catBounds[uc]};
  }
};

#if 0
inline void GenericOperand::setLinkedPos(uint16_t pos) {
  if (auto asInstrRef = ref.dyn_as<InstrRef>())
    asInstrRef.operand(ref.getCustom())->ref.setCustom(pos);
  else
    refdDefUse().refs[ref.getCustom()].ref.setCustom(pos);
}
#endif

template <typename T> void OperandRef::replace(FatDynObjRef<T> newRef) const {
  auto &op = (**this);
  if (Operand::isDefUseOperand(op.ref)) {
    assert(this->isDef() ==
           op.ref.getCustom() < op.customFat<InstrDefUse>()->getNumDefs());
    op.customFat<InstrDefUse>()->erase(*this);
  }
  op.ref = newRef;
  InlineStorageRef<T *>{op.custom}.emplace(newRef.getPtr());
  if (Operand::isDefUseOperand(op.ref))
    addToDefUse();
}

inline void OperandRef::addToDefUse() const {
  assert(Operand::isDefUseOperand(getRef()));
  (*this)->customFat<InstrDefUse>()->insert(*this);
}

inline void OperandRef::destroy() {
  if (Operand::isDefUseOperand((**this).ref)) {
    (*this)->customFat<InstrDefUse>()->erase(*this);
  }
}

struct UniqueOperand {
  Instr *instr;
  uint32_t idx;
  bool operator==(const UniqueOperand &o) const {
    return instr == o.instr && idx == o.idx;
  }
};

} // namespace dyno

template <> struct std::hash<dyno::UniqueOperand> {
  size_t operator()(const dyno::UniqueOperand &op) {
    return hash_combine64(hash_u64(reinterpret_cast<uintptr_t>(op.instr)),
                          op.idx);
  }
};

namespace dyno {

inline TwoLevelMap<UniqueOperand, uint32_t> linkIdxSpillMap;

// to be called on instr def use side OperandRefs.
inline void OperandRef::setLinkIdx(uint32_t idx) {
  constexpr auto maxV =
      std::numeric_limits<decltype((*this)->ref.getCustom())>::max();
  if (idx < maxV) [[likely]] {
    (*this)->ref.setCustom(idx);
  } else {
    (*this)->ref.setCustom(maxV);

    // not cleared to avoid slowing down fast path.
    linkIdxSpillMap.insertOrAssign(UniqueOperand(instr().getPtr(), getNum()),
                                   idx);
  }
}

// to be called on (temporary) instr side OperandRefs
inline uint32_t OperandRef::getLinkIdx() {
  constexpr auto maxV =
      std::numeric_limits<decltype((*this)->ref.getCustom())>::max();
  auto custom = (*this)->ref.getCustom();
  if (custom < maxV) [[likely]] {
    return custom;
  } else {
    auto it = linkIdxSpillMap.find(UniqueOperand(instr().getPtr(), getNum()));
    assert(it != linkIdxSpillMap.end() && "operand spill bug");
    return it.val();
  }
}

} // namespace dyno

template <> struct DenseMapInfo<dyno::OperandRef> {
  static dyno::OperandRef getEmptyKey() {
    return dyno::OperandRef{
        dyno::FatObjRef<dyno::Instr>{dyno::ObjID::invalid(), nullptr, 0}};
  }
  // optional only
  static dyno::OperandRef getTombstoneKey() = delete;
  static unsigned getHashValue(const dyno::OperandRef &k) = delete;
  static bool isEqual(const dyno::OperandRef &lhs,
                      const dyno::OperandRef &rhs) {
    return lhs.instr() == rhs.instr();
  }
};
