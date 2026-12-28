#pragma once

#include "support/ArrayRef.h"
#include "support/Bits.h"
#include "support/Ranges.h"
#include "support/SmallVec.h"
#include <algorithm>
#include <array>
#include <bit>
#include <cassert>
#include <cstdint>
#include <functional>
#include <optional>
#include <print>
#include <utility>

namespace dyno {

template <typename T>
constexpr unsigned tt_increment_plane_num =
    std::bit_width(unsigned(std::numeric_limits<T>::digits)) - 1;

template <typename T> constexpr T tt_increment_plane(unsigned k) {
  unsigned halfPeriod = 1 << k;
  return repeatBits<T>(bit_mask_ones<T>(halfPeriod, halfPeriod),
                       2 * halfPeriod);
}

template <typename T> consteval auto tt_increment_planes_eval() {
  std::array<T, tt_increment_plane_num<T>> arr;
  for (unsigned i = 0; i < arr.size(); ++i) {
    arr[i] = tt_increment_plane<T>(i);
  }
  return arr;
}

template <typename T>
constexpr auto tt_increment_planes = tt_increment_planes_eval<T>();

template <typename T> constexpr T tt_swap_plane(unsigned lo, unsigned hi) {
  return tt_increment_plane<T>(lo) & ~tt_increment_plane<T>(hi);
}

template <typename T> consteval auto tt_swap_planes_eval() {
  constexpr unsigned N = tt_increment_plane_num<T>;
  std::array<std::array<T, N>, N> arr{};
  for (unsigned lo = 0; lo < N; ++lo) {
    for (unsigned hi = lo + 1; hi < N; ++hi)
      arr[lo][hi] = tt_swap_plane<T>(lo, hi);
  }
  return arr;
}

template <typename T> constexpr auto tt_swap_planes = tt_swap_planes_eval<T>();

using TTPerm = std::array<uint8_t, tt_increment_plane_num<uint64_t>>;

// Invariant: TruthTable with n variables is replicate()d to MaxVars
class TruthTable {
public:
  using truth_t = uint64_t;
  static constexpr unsigned MaxVars = 6;
  static_assert(std::tuple_size_v<TTPerm> == MaxVars);

private:
  truth_t truth;

public:
  static constexpr unsigned size(unsigned numVars) {
    return bit_mask<unsigned>(numVars);
  }
  static constexpr truth_t mask(unsigned numVars) {
    return bit_mask_ones<truth_t>(size(numVars));
  }
  constexpr TruthTable() : truth(0) {}
  constexpr explicit TruthTable(truth_t t) : truth(t) {}

  constexpr truth_t raw() const { return truth; }
  constexpr truth_t raw(unsigned numVars) const {
    return truth & mask(numVars);
  }

  std::string format(unsigned numVars) {
    auto res = std::format("{:0{}b}", raw(numVars), size(numVars));
    std::reverse(res.begin(), res.end());
    return res;
  }

  static constexpr TTPerm identityPerm() {
    TTPerm perm;
    for (unsigned i = 0; i < MaxVars; ++i)
      perm[i] = i;
    return perm;
  }

  static constexpr TruthTable identity(unsigned var) {
    return TruthTable(tt_increment_planes<truth_t>[var]);
  }

  // Make all vars > numVars identity inputs.
  constexpr TruthTable replicate(unsigned numVars) const {
    return TruthTable(repeatBits(raw(numVars), size(numVars)));
  }

  constexpr TruthTable negateVar(unsigned var) const {
    // tt plane for var:          2^var 0s | 2^var 1s (repeated)
    // negated plane for the var: 2^var 1s | 2^var 0s (repeated)
    // we need to swap it back, so: shift: 2^var, msk: negated plane
    return TruthTable(bit_shift_swap(truth, ~identity(var).truth, 1u << var));
  }

  constexpr TruthTable negateVars(unsigned varMask) const {
    TruthTable res = *this;
    for (; varMask; varMask &= varMask - 1)
      res = res.negateVar(std::countr_zero(varMask));
    return res;
  }

  constexpr TruthTable swapVarsLoHi(unsigned lo, unsigned hi) const {
    assert(lo <= hi);
    // Let x_lo and x_hi be the inputs that need to be swapped.
    // x_lo 0 1 0 1 0 1 0 1 <- x_lo plane
    // x_hi 0 0 1 1 0 0 1 1 <- x_hi plane
    // row  0 1 2 3 4 5 6 7 <- bit idx of the truth table
    // The goal is to swap exactly those rows in the truthtable
    // where x_lo != x_hi and the other vars are equal.
    // The row can be expressed like this:
    // row idx = x_lo * 2^lo + ... + x_hi * 2^hi
    // (... are the terms for the other vars)
    // We can compute the row idxs for the x_lo != x_hi cases:
    // row idx for x_lo=0, x_hi=1: r_hi = 0 * 2^lo + ... + 1 * 2^hi
    //                                  = ... + 2^hi
    // row idx for x_lo=1, x_hi=0: r_lo = 1 * 2^lo + ... + 0 * 2^hi
    //                                  = 2^lo + ...
    // Because the other vars are equal, the ... terms are also equal!
    // The row shift we need is exaclyt r_hi - r_lo.
    // Thus, shift = r_hi - r_lo = 2^hi - 2^lo (the ... terms cancel out).
    // We need to swap exactly those rows where x_lo != x_hi,
    // so tt_plane(lo) ^ tt_plane(hi), but we give only the lo bits to the mask,
    // thus msk = tt_plane(lo) & ~tt_plane(hi)
    return TruthTable(bit_shift_swap(truth, tt_swap_planes<truth_t>[lo][hi],
                                     (1u << hi) - (1u << lo)));
  }

  constexpr TruthTable permuteVars(const TTPerm &perm, unsigned numVars) const {
    // Selection sort the perm array, and in parallel swap the vars.
    // This replicates the order of perm inside the TruthTable.
    TruthTable res = *this;
    TTPerm cur = identityPerm();
    for (unsigned i = 0; i < numVars; ++i) {
      auto it = std::find(cur.begin() + i, cur.begin() + numVars, perm[i]);
      assert(it != cur.begin() + numVars);
      unsigned j = it - cur.begin();
      if (j == i)
        continue;
      res = res.swapVarsLoHi(i, j);
      std::swap(cur[i], cur[j]);
    }
    return res;
  }

  static constexpr TruthTable zero() { return TruthTable(0); }
  static constexpr TruthTable one() { return TruthTable(~truth_t(0)); }

  constexpr auto term(unsigned i) { return DynBoolField(truth, i); };
  constexpr auto term(unsigned i) const { return DynBoolField(truth, i); };

  TruthTable expandSlow(ArrayRef<uint8_t> varMap, unsigned numNewVars) const {
    assert(numNewVars <= MaxVars);
    assert(varMap.size() < numNewVars);
    TruthTable res;
    unsigned numTerms = size(numNewVars);
    // Calculate each minterm for the expanded TruthTable
    for (unsigned iTerm = 0; iTerm < numTerms; ++iTerm) {
      unsigned oldTerm = 0;
      for (unsigned i = 0; i < varMap.size(); ++i) {
        if (bit_select(iTerm, varMap[i]))
          oldTerm |= bit_mask<unsigned>(i);
      }
      if (term(oldTerm))
        res.term(iTerm).set();
    }
    return res.replicate(numNewVars);
  }

  TruthTable expand(ArrayRef<uint8_t> varMap, unsigned numNewVars) const {
    assert(numNewVars <= MaxVars);
    assert(Range{varMap}.is_sorted(std::less_equal<uint8_t>()));
    assert(varMap.empty() || varMap.back() < numNewVars);
    assert(*this == replicate(varMap.size()));
    TruthTable res = *this;
    for (unsigned i = varMap.size(); i-- > 0;)
      res = res.swapVarsLoHi(i, varMap[i]);
    return res;
  }

  constexpr TruthTable operator&(TruthTable other) const {
    return TruthTable(truth & other.truth);
  }
  constexpr TruthTable operator|(TruthTable other) const {
    return TruthTable(truth | other.truth);
  }
  constexpr TruthTable operator^(TruthTable other) const {
    return TruthTable(truth ^ other.truth);
  }
  constexpr TruthTable operator~() const { return TruthTable(~truth); }

  constexpr bool operator==(TruthTable other) const {
    return truth == other.truth;
  }
  constexpr bool operator!=(TruthTable other) const {
    return truth != other.truth;
  }

  constexpr TruthTable inverted() const { return ~(*this); }

  constexpr bool isConst() const { return *this == zero() || *this == one(); }

  constexpr std::optional<std::pair<unsigned, bool>>
  findIdentity(unsigned numVars) const {
    for (unsigned var = 0; var < numVars; ++var)
      for (bool negated : {false, true})
        if (*this == (negated ? ~identity(var) : identity(var)))
          return std::pair{var, negated};
    return std::nullopt;
  }
};

class CareTruthTable {
public:
  TruthTable truth;
  TruthTable care;

  constexpr bool isCare(unsigned row) const { return care.term(row); }
  constexpr bool isDC(unsigned row) const { return !care.term(row); }

  constexpr bool matches(const CareTruthTable &other) const {
    return ((truth ^ other.truth) & care & other.care) == TruthTable::zero();
  }

  constexpr bool matches(TruthTable tt) const {
    return ((truth ^ tt) & care) == TruthTable::zero();
  }

  constexpr CareTruthTable replicate(unsigned numVars) const {
    return {truth.replicate(numVars), care.replicate(numVars)};
  }

  constexpr CareTruthTable negateVar(unsigned var) const {
    return {truth.negateVar(var), care.negateVar(var)};
  }

  constexpr CareTruthTable swapVarsLoHi(unsigned lo, unsigned hi) const {
    return {truth.swapVarsLoHi(lo, hi), care.swapVarsLoHi(lo, hi)};
  }

  constexpr std::optional<bool> findConst() const {
    if (matches(TruthTable::zero()))
      return false;
    if (matches(TruthTable::one()))
      return true;
    return std::nullopt;
  }

  constexpr std::optional<std::pair<unsigned, bool>>
  findIdentity(unsigned numVars) const {
    for (unsigned var = 0; var < numVars; ++var)
      for (bool negated : {false, true})
        if (matches(negated ? ~TruthTable::identity(var)
                            : TruthTable::identity(var)))
          return std::pair{var, negated};
    return std::nullopt;
  }

  constexpr unsigned findSupport(unsigned numVars) const {
    unsigned varMask = 0;
    for (unsigned var = 0; var < numVars; ++var)
      if (!matches(negateVar(var)))
        varMask |= bit_mask<unsigned>(var);
    return varMask;
  }

  constexpr unsigned findMinDepth(unsigned numVars, unsigned arity) const {
    unsigned support = std::popcount(findSupport(numVars));
    unsigned depth = 0;
    for (unsigned reach = 1; reach < support; reach *= arity)
      ++depth;
    return depth;
  }

  SmallVec<std::pair<unsigned, unsigned>, 16>
  findSymmetric(unsigned numVars) const {
    SmallVec<std::pair<unsigned, unsigned>, 16> pairs;
    for (unsigned hi = 1; hi < numVars; ++hi)
      for (unsigned lo = 0; lo < hi; ++lo) {
        CareTruthTable swapped = swapVarsLoHi(lo, hi);
        if (swapped.care == care && matches(swapped))
          pairs.emplace_back(lo, hi);
      }
    return pairs;
  }
};

struct NPNTransform {
  TTPerm perm = TruthTable::identityPerm();
  uint8_t inNeg = 0;
  bool outNeg = false;

  constexpr TruthTable apply(TruthTable tt, unsigned numVars) const {
    TruthTable res = tt.permuteVars(perm, numVars).negateVars(inNeg);
    return outNeg ? ~res : res;
  }

  constexpr NPNTransform inverse(unsigned numVars) const {
    NPNTransform res;
    res.outNeg = outNeg;
    for (unsigned i = 0; i < numVars; ++i) {
      res.perm[perm[i]] = i;
      if (bit_select(inNeg, i))
        res.inNeg |= bit_mask<uint8_t>(perm[i]);
    }
    return res;
  }

  template <typename T>
  [[gnu::always_inline]] constexpr BitIO<T> map(BitIO<T> io, unsigned numVars) {
    unsigned permBits = clog2(numVars);
    for (unsigned i = 0; i < numVars; ++i)
      io.map(perm[i], permBits);
    io.map(inNeg, numVars);
    io.map(outNeg, 1);
    return io;
  }

  template <typename Fn>
  static constexpr void forEach(TruthTable tt, unsigned numVars, Fn fn) {
    NPNTransform t;
    do {
      TruthTable cur = tt.permuteVars(t.perm, numVars);
      t.inNeg = 0;
      for (unsigned step = 1;; ++step) {
        t.outNeg = false;
        fn(cur, t);
        t.outNeg = true;
        fn(~cur, t);
        if (step == bit_mask<unsigned>(numVars))
          break;
        unsigned var = std::countr_zero(step);
        cur = cur.negateVar(var);
        t.inNeg ^= bit_mask<uint8_t>(var);
      }
    } while (std::next_permutation(t.perm.begin(), t.perm.begin() + numVars));
  }
};

struct NPNMatch {
  TruthTable canon;
  NPNTransform transform;

  static constexpr NPNMatch canonicalize(TruthTable tt, unsigned numVars) {
    assert(tt == tt.replicate(numVars));
    NPNMatch best{tt, NPNTransform()};
    NPNTransform::forEach(best.canon, numVars,
                          [&](TruthTable cur, const NPNTransform &t) {
                            if (cur.raw(numVars) < best.canon.raw(numVars))
                              best = {cur, t};
                          });
    best.transform = best.transform.inverse(numVars);
    return best;
  }
};

} // namespace dyno
