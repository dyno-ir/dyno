#pragma once

#include "dyno/CFG.h"
#include "dyno/Constant.h"
#include "dyno/Context.h"
#include "dyno/MutInstr.h"
#include "dyno/Obj.h"
#include "dyno/Pass.h"
#include "hw/AutoDebugInfo.h"
#include "hw/FlipFlop.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/HWInstr.h"
#include "hw/HWPrinter.h"
#include "hw/HWValue.h"
#include "hw/IDs.h"
#include "hw/LoadStore.h"
#include "hw/Module.h"
#include "hw/Wire.h"
#include "hw/analysis/KnownBits.h"
#include "hw/analysis/PipelineAnalysis.h"
#include "hw/analysis/RegisterValue.h"
#include "hw/analysis/WireVariable.h"
#include "support/Any.h"
#include "support/ArrayRef.h"
#include "support/Bits.h"
#include "support/Debug.h"
#include "support/DenseMap.h"
#include "support/DynBitSet.h"
#include "support/ErrorRecovery.h"
#include "support/Optional.h"
#include "support/RTTI.h"
#include "support/Ranges.h"
#include "support/SmallVec.h"
#include "support/StringRef.h"
#include <algorithm>
#include <bit>
#include <cmath>
#include <cstdint>
#include <ostream>
#include <print>
#include <string>
#include <type_traits>

namespace dyno {

class MemoryMappingPass : public Pass<MemoryMappingPass> {
  Context &ctx;

public:
#define CONFIG_STRUCT_LAMBDA(FIELD, ENUM)                                      \
  /* experimental, combine ports to make wider ports, e.g. 2r memory -> 1 wide \
   * read. mainly useful for wide ROMs or asymmetric r/w width, otherwise      \
   * limited by other port */                                                  \
  FIELD(bool, virtualWidePorts, false)                                         \
  /* 1 / this is maximum bits or bandwidth wasted, whatever is more limiting   \
   */                                                                          \
  FIELD(uint32_t, maxRepeatCountFactor, 8)                                     \
  /* Mostly for performance (todo: bump when matching no longer quadratic) */  \
  FIELD(uint32_t, maxInitRepeatCount, 100)
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

private:
  struct PortFrag {
    uint32_t dstAddr;
    uint32_t len;
    Optional<uint32_t> mapping = nullopt;

    PortFrag(const PortFrag &) = default;
    PortFrag(PortFrag &&) = default;
    PortFrag &operator=(const PortFrag &) = default;
    PortFrag &operator=(PortFrag &&) = default;

    PortFrag(uint32_t dstAddr, uint32_t len) : dstAddr(dstAddr), len(len) {}
    PortFrag(uint32_t dstAddr, uint32_t len, uint32_t idx)
        : dstAddr(dstAddr), len(len), mapping(idx) {};

    bool overwrites(PortFrag &other) { return true; }
    bool fuses(PortFrag &other) { return false; }
    bool intersects(PortFrag &other) { return false; }

    PortFrag intersect(PortFrag &other) {
      PortFrag frag = *this;
      mapping = other.mapping;
      return frag;
    }

    bool abstractEquals(const PortFrag &o) const {
      return mapping == o.mapping;
    }
  };

  class PortPartition : public GenericPartitions<PortFrag, 4> {
    uint32_t lastCoveredAddr = 0;
    uint32_t lastCoveredBits = 0;

  public:
    using GenericPartitions::GenericPartitions;

    template <typename... Args>
    void writeSingle(uint32_t dstAddr, uint32_t len, Args &&...args) {
      if (dstAddr < lastCoveredAddr)
        lastCoveredAddr = lastCoveredBits = 0;
      GenericPartitions::writeSingle(dstAddr, len, std::forward<Args>(args)...);
    }

    bool isCovered(uint32_t addr, uint32_t len) {
      // oob is covered
      if (addr >= getLen())
        return true;
      auto it = getInsertIt(addr);
      if (!it->mapping)
        return false;

      while (it->dstAddr + it->len < addr + len) {
        ++it;
        if (!it->mapping)
          return false;
      }

      return true;
    }

    uint32_t getNumCoveredBits(uint32_t addr, uint32_t len) {
      uint32_t numBits = 0;
      forActiveRegions(addr, len,
                       [&](uint32_t, uint32_t actLen) { numBits += actLen; });
      return numBits;
    }

    uint32_t getNumCoveredBitsBelow(uint32_t addr) {
      if (addr < lastCoveredAddr)
        lastCoveredAddr = lastCoveredBits = 0;
      lastCoveredBits +=
          getNumCoveredBits(lastCoveredAddr, addr - lastCoveredAddr);
      lastCoveredAddr = addr;
      return lastCoveredBits;
    }

    // calls callback(addr, len) for all active regions in the larger addr+:len
    // range
    void forActiveRegions(uint32_t addr, uint32_t len, auto &&callback) {
      if (addr >= getLen() || len == 0)
        return;
      auto it = getInsertIt(addr);
      do {
        auto overlap = it->len - (addr - it->dstAddr);
        if (it->mapping) {
          callback(addr, std::min(overlap, len));
        }
        if (overlap >= len)
          break;
        addr += overlap;
        len -= overlap;

        ++it;
      } while (1);
    }
  };

  template <typename RefT> static Optional<uint32_t> getMinFact(RefT ref) {
    auto facts = ref.terms().transform(
        [](size_t, AddressGenTermOperand op) { return op.getFact(); });
    auto min = *facts.min();
    if (!facts.all([&](uint32_t fact) { return fact % min == 0; }))
      return nullopt;
    return min;
  }

  struct BoundPort {
    ObjRef<HWPtr> addr = nullref;
    uint32_t idxOffs = 0; // only used for virtual wide ports
  };
  struct MemoryMapping {
    // metadata attached to model ports (small vec forrepeatCount duplicated
    // ports)
    SmallDenseMap<ObjRef<HWPtr>, SmallVec<BoundPort, 4>> boundPorts;

    // metadata attached to model triggers (small vec for repeatCount duplicated
    // ports)
    SmallDenseMap<ObjRef<Trigger>, SmallVec<ObjRef<Trigger>, 4>> boundTriggers;

    // maps actual load/store ports to model load/store ports
    SmallVec<PortPartition, 2> storePartitions;
    SmallVec<PortPartition, 4> loadPartitions;

    // mask on wide model load/store, to disable bits for smaller memories
    PortPartition modelRangeEnable;

    uint32_t repeatCount;
    uint32_t tgtAdjModelWidth;

    uint64_t cost;

    // todo efficient
    uint32_t getAdjModelWidth() const {
      uint32_t sum = 0;
      for (auto &frag : modelRangeEnable.frags)
        if (frag.mapping)
          sum += frag.len;
      return sum;
    }
  };
  struct MemoryMapper {

    static constexpr auto filterStore = [](OperandRef op) {
      return op.instr().isOpc(HW_MEM_STORE);
    };
    static constexpr auto filterLoad = [](OperandRef op) {
      return op.instr().isOpc(HW_MEM_LOAD);
    };
    static constexpr auto getInstr = [](size_t, auto op) { return op.instr(); };
    Config &config;
    RegisterIRef actual;
    RegisterIRef model;
    uint32_t modelPortWidth, actualStoresWidth, modelStoresWidth,
        actualLoadsWidth, modelLoadsWidth, actualPortsLCM;

    // for convenience, actual/model store port arrays
    // actual: RTL memory we want to map
    // model: primitive memory, conceptually repeated mapping.repeatCount times
    SmallVec<MemStoreIRef, 4> actualStores;
    SmallVec<MemStoreIRef, 4> modelStores;
    SmallVec<MemLoadIRef, 4> actualLoads;
    SmallVec<MemLoadIRef, 4> modelLoads;

    SmallVec<PipelineAnalysis::Pipeline, 4> actLoadPipelines;
    SmallVec<PipelineAnalysis::Pipeline, 4> modLoadPipelines;

    // interesting state goes in mapping so we can save/restore. idea is explore
    // multiple mappings and restore the best. state that's directly here in
    // MemoryMapper (not mapping) is easy to recompute (done in constructor).
    MemoryMapping mapping;

    // (i*numPorts+:numPorts) is bit field of ports mutually exclusive with port
    // i
    UnsizedBitSet<SmallVec<uint64_t, 1>> modExclMatrix;
    UnsizedBitSet<SmallVec<uint64_t, 1>> actExclMatrix;

    static UnsizedBitSet<SmallVec<uint64_t, 1>>
    computeExclusionMatrix(Context &ctx, ArrayRef<MemLoadIRef> loads,
                           ArrayRef<MemStoreIRef> stores) {
      unsigned totalPorts = loads.size() + stores.size();
      UnsizedBitSet<SmallVec<uint64_t, 1>> mat(totalPorts * totalPorts);
      DeriveBitsAnalysis deriveBits{ctx};

      // check for implicit load enables. instead of these could also prop
      // FF/MUXs enable in instcombine, requires disabling assume opt
      // transiently tho.
      auto getLoadImplicitEn = [](MemLoadIRef load) -> WireRef {
        // todo: multiple uses but same/common enable?
        auto data = load.def()->as<WireRef>();
        auto use = data.getSingleUse();
        if (!use)
          return nullref;
        auto instr = use->instr();
        switch (*instr.getDialectOpcode()) {
        case *HW_ONEHOT_MUX: {
          auto idx = *use - instr.other_begin();
          if ((idx & 1) != 1) // must be mux data, not sel
            return nullref;
          return instr.other(idx & ~1ULL).dyn_as<WireRef>();
        }
        case *HW_FLIP_FLOP:
        case *HW_FLIP_FLOP_SRST: {
          auto asFF = instr.as<FlipFlopIRef>();
          if (asFF.classifyUse(*use) != FlipFlopIRef::D)
            return nullref;
          return asFF.clkEnRaw().dyn_as<WireRef>();
        }
        case *HW_ASSUME: {
          if (*use != instr.other_begin())
            return nullref;
          return instr.other(1)->as<WireRef>();
        }
        }
        return nullref;
      };

      auto markDependant = [&](unsigned enabledPort) {
        for (auto [i, port] : Range{loads}.enumerate()) {
          if (i == enabledPort)
            continue;
          auto en = port.en();
          if (!en && !(en = getLoadImplicitEn(port)))
            continue;
          auto val = deriveBits.knownBits.getKnownBits(en);
          if (val.valueEquals(0))
            mat[enabledPort * totalPorts + i] = 1;
        }
        for (auto [i_st, port] : Range{stores}.enumerate()) {
          auto i = i_st + loads.size();
          if (i == enabledPort)
            continue;
          auto en = port.en();
          if (!en)
            continue;
          auto val = deriveBits.knownBits.getKnownBits(en);
          if (val.valueEquals(0))
            mat[enabledPort * totalPorts + i] = 1;
        }
      };

      for (auto [i, port] : Range{loads}.enumerate()) {
        auto en = port.en();
        if (!en && !(en = getLoadImplicitEn(port)))
          continue;
        deriveBits.propKnownValueUp(en, BigInt::fromU32(true, 1));
        markDependant(i);
        deriveBits.clearCache();
      }
      for (auto [i_st, port] : Range{stores}.enumerate()) {
        auto i = i_st + loads.size();
        auto en = port.en().dyn_as<WireRef>();
        if (!en)
          continue;
        deriveBits.propKnownValueUp(en, BigInt::fromU32(true, 1));
        markDependant(i);
        deriveBits.clearCache();
      }

      return mat;
    }

    MemoryMapper(Context &ctx, Config &config, RegisterIRef actual,
                 RegisterIRef model)
        : config(config), actual(actual), model(model),
          actualStores(
              actual.oref().uses().filter(filterStore).transform(getInstr)),
          modelStores(
              model.oref().uses().filter(filterStore).transform(getInstr)),
          actualLoads(
              actual.oref().uses().filter(filterLoad).transform(getInstr)),
          modelLoads(
              model.oref().uses().filter(filterLoad).transform(getInstr)),
          mapping{{}, {}, (actualStores.size()), (actualLoads.size()), {}, 0,
                  0,  0} {
      // sort by actual position in parent block
      auto sort = [&](auto range) {
        range.sort([&](auto a, auto b) {
          return a.iter(ctx).getPos() < b.iter(ctx).getPos();
        });
      };
      auto sortLoadStoresByPriority = [&](auto &loads, auto &stores) {
        assert(loads.empty() || stores.empty() ||
               loads.front().parentBlock(ctx) ==
                   stores.front().parentBlock(ctx));
        assert(Range{stores}
                   .tf([&](auto st) { return st.parentBlock(ctx); })
                   .all_equal());
        assert(Range{loads}
                   .tf([&](auto ld) { return ld.parentBlock(ctx); })
                   .all_equal());

        // sort the block to make pos comparable
        if (!loads.empty())
          loads.front().parentBlock(ctx).sort();
        else if (!stores.empty())
          stores.front().parentBlock(ctx).sort();

        if (!loads.empty())
          sort(Range{loads});
        if (!stores.empty())
          sort(Range{stores});
      };
      sortLoadStoresByPriority(modelLoads, modelStores);
      sortLoadStoresByPriority(actualLoads, actualStores);

      modelPortWidth = *getMinFact(modelStores[0]);
      assert(Range{modelStores}.all(
          [&](auto st) { return *getMinFact(st) == modelPortWidth; }));
      assert(Range{modelLoads}.all(
          [&](auto ld) { return *getMinFact(ld) == modelPortWidth; }));
      actualStoresWidth =
          Range{actualStores}
              .transform([](size_t, MemStoreIRef st) { return st.getLen(); })
              .sum();
      actualLoadsWidth =
          Range{actualLoads}
              .transform([](size_t, MemLoadIRef ld) { return ld.getLen(); })
              .sum();
      modelStoresWidth =
          Range{modelStores}
              .transform([](size_t, MemStoreIRef st) { return st.getLen(); })
              .sum();
      modelLoadsWidth =
          Range{modelLoads}
              .transform([](size_t, MemLoadIRef ld) { return ld.getLen(); })
              .sum();

      auto storesLCM =
          Range{actualStores}
              .transform([](size_t, MemStoreIRef st) { return st.getLen(); })
              .lcm();
      auto loadsLCM =
          Range{actualLoads}
              .transform([](size_t, MemLoadIRef ld) { return ld.getLen(); })
              .lcm();
      actualPortsLCM = std::lcm(storesLCM, loadsLCM);

      for (auto ld : modelLoads)
        modLoadPipelines.emplace_back(
            PipelineAnalysis::getOutPipeline(ld.value()));

      for (auto ld : actualLoads)
        actLoadPipelines.emplace_back(
            PipelineAnalysis::getOutPipeline(ld.value()));

      // How many times to repeat the model memory. This is a lower bound, other
      // constraints may push this up, if mapping fails we search upwards. Lower
      // bound is set by bandwidth and/or capacity.
      mapping.repeatCount =
          *InitListRange{
              round_up_div(actualStoresWidth, modelStoresWidth),
              round_up_div(actualLoadsWidth, modelLoadsWidth),
              round_up_div(*actual.getNumBits(), *model.getNumBits())}
               .max();

      modExclMatrix = computeExclusionMatrix(ctx, modelLoads, modelStores);
      actExclMatrix = computeExclusionMatrix(ctx, actualLoads, actualStores);
    }

    // if true & newly mapped also returns functor to undo the mapping
    template <typename RefT> struct AutoRollback {
      AutoRollback(const AutoRollback &) = delete;
      AutoRollback(AutoRollback &&o) {
        trigger = std::exchange(o.trigger, nullptr);
      }
      AutoRollback &operator=(const AutoRollback &) = delete;
      AutoRollback &operator=(AutoRollback &&o) {
        if (trigger)
          *trigger = nullref;
        trigger = std::exchange(o.trigger, nullptr);
        return *this;
      }
      AutoRollback() = default;
      AutoRollback(RefT *trigger) : trigger(trigger) {};

      RefT *trigger = nullptr;
      ~AutoRollback() {
        if (trigger)
          *trigger = nullref;
      }
      void commit() { trigger = nullptr; }
    };
    std::pair<bool, AutoRollback<ObjRef<Trigger>>>
    mapTrigger(TriggerRef act, TriggerRef mod, uint32_t repIdx) {
      if (act->size() != mod->size())
        return {false, {}};
      auto &mapped = mapping.boundTriggers
                         .findOrInsert(mod, {mapping.repeatCount, nullref})
                         .second.val()[repIdx];
      if (mapped)
        return {mapped == act, {}};
      for (unsigned i = 0; i < act->size(); i++) {
        if (mod->getMode(i) != act->getMode(i))
          return {false, {}};
      }
      mapped = act;
      return {true, {&mapped}};
    }

    void visualize(std::ostream &os) {
      uint32_t totalWidth = mapping.modelRangeEnable.getLen();
      uint32_t S_max = modelPortWidth;
      auto getLen = [](size_t, auto p) { return p.getLen(); };
      uint32_t S_min = std::min(*Range{modelStores}.transform(getLen).min(),
                                *Range{modelLoads}.transform(getLen).min());
      auto getNewIdx = [&](uint32_t j) { return j + (j / S_min); };

      auto visualizePorts = [&](StringRef label, auto &partitions,
                                auto &modelPorts) {
        std::print(os, "{}:\n", label);
        for (size_t i = 0; i < modelPorts.size(); ++i) {
          std::print(os, "  Port {}: ", i);
          uint32_t rowLen =
              totalWidth + (totalWidth > 0 ? (totalWidth - 1) / S_min : 0);
          std::string row(rowLen, ' ');
          uint32_t portWidth = modelPorts[i].getLen();
          for (uint32_t j = S_min; j < totalWidth; j += S_min)
            if (j % portWidth == 0)
              row[getNewIdx(j) - 1] = '|';
          for (uint32_t r = 0; r < mapping.repeatCount; ++r) {
            uint32_t modelBase = r * S_max + modelPorts[i].base();
            uint32_t portLen = modelPorts[i].getLen();
            for (uint32_t j = modelBase;
                 j < modelBase + portLen && j < totalWidth; ++j)
              row[getNewIdx(j)] = '.';
            for (size_t actIdx = 0; actIdx < partitions.size(); ++actIdx) {
              for (auto &frag : partitions[actIdx].frags) {
                if (frag.mapping &&
                    *frag.mapping == r * modelPorts.size() + i) {
                  for (uint32_t j = modelBase;
                       j < modelBase + portLen && j < totalWidth; ++j) {
                    if (mapping.modelRangeEnable.isCovered(j, 1))
                      row[getNewIdx(j)] = '0' + (actIdx % 10);
                  }
                }
              }
            }
          }
          std::print(os, "{}\n", row);
        }
      };
      visualizePorts("Store Mapping", mapping.storePartitions, modelStores);
      visualizePorts("Load Mapping", mapping.loadPartitions, modelLoads);
      std::print(os, "Enable:   ");
      uint32_t rowLen =
          totalWidth + (totalWidth > 0 ? (totalWidth - 1) / S_min : 0);
      std::string enableRow(rowLen, ' ');
      for (auto &frag : mapping.modelRangeEnable.frags) {
        if (frag.mapping) {
          for (uint32_t j = frag.dstAddr; j < frag.dstAddr + frag.len; ++j)
            if (j < totalWidth)
              enableRow[getNewIdx(j)] = '_';
        }
      }
      std::print(os, "{}\n", enableRow);
    }

    auto findMutuallyExclusive(uint32_t portIdx, uint32_t numPorts,
                               UnsizedBitSet<SmallVec<uint64_t, 1>> &mat)
        -> Optional<uint32_t> {
      auto rng = IntRange(portIdx * numPorts, (portIdx + 1) * numPorts);
      for (auto i : rng) {
        if (!mat[i])
          continue;
        return i % numPorts;
      }
      return nullopt;
    }

    template <typename RefT>
    // todo: check with reverse priority on the two mutex ports.
    auto checkExclusivity(uint32_t actPortIdx, uint32_t modPortIdx) {
      unsigned numModLoadsStores = modelLoads.size() + modelStores.size();
      unsigned numActLoadsStores = actualLoads.size() + actualStores.size();

      // check exclusivity: if model port is only available when certain
      // others disabled we need the same restriction in actual to proceed
      auto depIdx = findMutuallyExclusive(
          modPortIdx +
              (std::is_same_v<RefT, MemStoreIRef> ? modelLoads.size() : 0),
          numModLoadsStores, modExclMatrix);
      if (!depIdx)
        return true;

      // actually needs to consider all possible deps, not just greedy first
      auto actDepIdx = findMutuallyExclusive(
          actPortIdx +
              (std::is_same_v<RefT, MemStoreIRef> ? actualLoads.size() : 0),
          numActLoadsStores, actExclMatrix);
      if (!actDepIdx)
        return false; // act port can't cover model port's dep
      if (!(*actDepIdx >= modelLoads.size()))
        return false; // load/load deps don't help (model has only load/store)
      auto actDepStIdx = *actDepIdx - modelLoads.size();

      // in act port we're trying to map,
      // check mapping for dependant port
      auto exclPortIdx = *depIdx;
      if (!(exclPortIdx >= modelLoads.size()))
        report_fatal_error(
            "load/load exclusivity in model memory not supported");
      exclPortIdx -= modelLoads.size();

      auto &frags = mapping.storePartitions[actDepStIdx].frags;
      auto it = Range{frags}.find_if(
          [&](auto &frag) { return frag.mapping == actDepStIdx; });
      if (it == frags.end())
        return false;
      // todo: check that's actually in right spot? can also add as req for
      // model memories.
      return true;
    }

    template <typename RefT>
    bool mapPorts(SmallVecImpl<PortPartition> &partitions,
                  SmallVecImpl<RefT> &actualPorts,
                  SmallVecImpl<RefT> &modelPorts) {
      DynBitSet<SmallVec<uint64_t, 4>> usedModelPort(modelPorts.size() *
                                                     mapping.repeatCount);

      SmallVec<uint32_t, 32> worklist(IntRange(actualPorts.size()).reverse());

      for (auto &part : partitions)
        part = {};

      // Usually the modelWidth is mapping.repeatCount * modelPortWidth. We can
      // slightly reduce it to e.g. implement a 32-bit wide memory with 2x
      // 18-bit model memories. This is done greedily via this function.
      auto setAdjModelWidth = [&](uint32_t repIdx, uint32_t offs,
                                  uint32_t numDisable) {
        auto globOffs = repIdx * modelPortWidth + offs;
        mapping.modelRangeEnable.writeSingle(globOffs, numDisable);

        bool fastBacktrack = true;

        // not enough bits -> downsize stripe count
        if (mapping.getAdjModelWidth() < mapping.tgtAdjModelWidth) {
          mapping.tgtAdjModelWidth =
              (mapping.getAdjModelWidth() / actualPortsLCM) * actualPortsLCM;
          // if depth too small, fail
          if ((mapping.tgtAdjModelWidth * getCombinedMax(modelLoads[0])) <
              *actual.getNumBits())
            return false;
          fastBacktrack = false;
        }

        if (fastBacktrack) {
          // for all actual ports check if fine
          for (auto actPortIdx : IntRange(actualPorts.size())) {
            PortPartition &part = partitions[actPortIdx];
            bool anyIntersect = false;
            // for now only check if any part covered -> clear, re add to
            // worklist

            for (PortFrag &frag : part.frags) {
              // undef or unmapped -> ignore
              if (!frag.mapping || *frag.mapping == usedModelPort.size())
                continue;
              uint32_t globIdx = *frag.mapping;
              uint32_t modStIdx = globIdx % modelPorts.size();
              uint32_t repIdx = globIdx / modelPorts.size();
              auto &modSt = modelPorts[modStIdx];

              uint32_t unadjBaseAddr = repIdx * modelPortWidth + modSt.base();
              uint32_t unadjBaseLen = modSt.getLen();

              if (unadjBaseAddr < globOffs + numDisable &&
                  globOffs < unadjBaseAddr + unadjBaseLen) {
                auto boundPortsIt = mapping.boundPorts.find(
                    modSt.addr().template as<HWPtrRef>());
                if (boundPortsIt && repIdx < boundPortsIt.val().size())
                  boundPortsIt.val()[repIdx] = {};
                if (modSt.trigger()) {
                  auto boundTriggersIt = mapping.boundTriggers.find(
                      modSt.trigger().template as<TriggerRef>());
                  if (repIdx < boundTriggersIt.val().size())
                    boundTriggersIt.val()[repIdx] = nullref;
                }
                usedModelPort[globIdx] = 0;
                frag.mapping = nullopt;
                anyIntersect = true;
              }
            }
            assert(!anyIntersect && "test assert to see if this ever hits. "
                                    "logic above should handle");

            part.defragment();
            if (anyIntersect)
              worklist.emplace_back(actPortIdx);

            continue;
          }
          Range{worklist}.sort(std::greater{});
          return true;
        }

        // restart from beginning
        worklist.clear();
        worklist.push_back_range(IntRange(actualPorts.size()).reverse());

        mapping.boundPorts.clear();
        mapping.boundTriggers.clear();

        usedModelPort.clearAllBits();
        for (auto &part : partitions)
          part = {};

        return true;
      };
    retry:

      while (!worklist.empty()) {
        auto actStIdx = worklist.pop_back_val();
        auto actSt = actualPorts[actStIdx];
        PortPartition &part = partitions[actStIdx];
        auto adjActPortLen = actSt.getLen();

        auto actFact = getMinFact(actSt);
        if (!*actFact)
          return false;
        auto subPortBoundary = actSt.getLen();

        // every port needs access to the full memory array. If a port is too
        // narrow, artifically widen it - we then later add MUXs to reduce it.
        assert(mapping.tgtAdjModelWidth % actSt.getLen() == 0);
        if (mapping.tgtAdjModelWidth % *actFact != 0) {
          // todo: canonicalize strided accesses early, then no need for this
          return false;
        }
        assert(mapping.tgtAdjModelWidth % *actFact == 0);
        if (adjActPortLen < mapping.tgtAdjModelWidth) {
          adjActPortLen = mapping.tgtAdjModelWidth;
        }

        if (part.getLen() == 0) {
          part = PortPartition{adjActPortLen};
          if (*actFact != actSt.getLen()) {
            // if the port doesn't actually access the whole factor size (e.g.
            // byte enable) mask off.
            uint32_t undefModelInst = usedModelPort.size();
            for (unsigned i = 0; i < (adjActPortLen / *actFact); i++) {
              auto baseIdx = *actFact * i;
              part.writeSingle(baseIdx + 0, actSt.base(), undefModelInst);
              auto idx = actSt.base() + actSt.getLen();
              part.writeSingle(baseIdx + idx, *actFact - idx, undefModelInst);
            }
          }
        }

        // operates on conceptual duplicated model stores. one
        // actualStore might need to be covered by multiple modelStores
        for (const auto globIdx : usedModelPort.unsetBitIdxs()) {
          uint32_t modStIdx = globIdx % modelPorts.size();
          auto &modSt = modelPorts[modStIdx];
          uint32_t repIdx = globIdx / modelPorts.size();

          if (std::is_same_v<RefT, MemLoadIRef>) {
            if (!checkExclusivity<MemLoadIRef>(actStIdx, modStIdx))
              continue;
          }

          const uint32_t modAddr = repIdx * modelPortWidth + modSt.base();
          auto adjModPortLen = mapping.modelRangeEnable.getNumCoveredBits(
              modAddr, modSt.getLen());

          if (adjModPortLen == 0)
            continue;

          // base address of duplicates is shifted.
          // their factor is implicitly multiplied by repIdx.
          const uint32_t baseAddr =
              mapping.modelRangeEnable.getNumCoveredBitsBelow(modAddr);
          auto adjAddr = baseAddr;

          // can't make loads faster, skip.
          // TODO: implement store fowarding & do not skip for stores
          if (modSt.port()->delay > modSt.port()->delay)
            continue;

          // load output pipelining
          if constexpr (std::is_same_v<RefT, MemLoadIRef>) {
            // model dictates required number of stages
            // but provides en/rst/init etc on stages
            if (!PipelineAnalysis::isImplementableWithPipe(
                    actLoadPipelines[actStIdx], modLoadPipelines[modStIdx]))
              continue;
          }

          // sub instance stores may not cross the striping boundaries
          if constexpr (std::is_same_v<RefT, MemStoreIRef>) {
            // todo: relax this rule for known-fused stores (e.g. bandwidth
            // increasing repeats)
            auto lowIdx = baseAddr / subPortBoundary;
            auto highIdx = (baseAddr + adjModPortLen - 1) / subPortBoundary;
            auto overflBits = (baseAddr + adjModPortLen - 1) -
                              ((lowIdx + 1) * subPortBoundary) + 1;

            if (lowIdx != highIdx) {
              // reenqueue
              worklist.emplace_back(actStIdx);
              //  if we set adjModelWidth we need to restart from beginning
              if (!setAdjModelWidth(repIdx,
                                    adjModPortLen - overflBits + modSt.base(),
                                    overflBits))
                return false;
              goto retry;
            }
          }

          // constant stuff - we can probably just define no const addr for
          // model mems
          if (modSt.addr().template is<ConstantRef>() ||
              actSt.addr().template is<ConstantRef>())
            report_fatal_error("expected non-constant address");

          auto fragAccessLen = std::min(part.getLen() - adjAddr, adjModPortLen);
          // If already covered attempt to move forward and cover more via idx
          // offset. (in general not good, wastes alignment)
          // todo: check that this works with byte enable
          bool cov;
          while ((cov = part.isCovered(adjAddr, fragAccessLen)) &&
                 (adjAddr - baseAddr) < adjModPortLen) {
            if (!config.virtualWidePorts)
              break;
            adjAddr += mapping.modelRangeEnable.getNumCoveredBits(
                0, mapping.modelRangeEnable.getLen());
          }
          // can't cover anything new, port is unused for now
          if (cov)
            continue;

          auto modPtr = modSt.addr().template as<ObjRef<HWPtr>>();
          auto actPtr = actSt.addr().template as<ObjRef<HWPtr>>();

          AutoRollback<ObjRef<Trigger>> triggerMapping;
          if (TriggerRef actTrig = actSt.trigger()) {
            TriggerRef modTrig = modSt.trigger();
            assert(modTrig && "expected trigger on model port");
            auto pair = mapTrigger(actTrig, modTrig, repIdx);
            if (!pair.first)
              continue;
            triggerMapping = std::move(pair.second);
          }

          auto &boundPorts =
              mapping.boundPorts
                  .findOrInsert(modPtr,
                                SmallVec<BoundPort, 4>(mapping.repeatCount))
                  .second.val();
          auto &modelPortMeta = boundPorts[repIdx];
          // address object is already bound to something else.
          if (modelPortMeta.addr != Any{actPtr, nullref}) {
            if (std::is_same_v<RefT, MemLoadIRef>) {
              auto dim = modelLoads.size() + modelStores.size();
              // mutually exclusive store bound to load's addr is OK
              for (size_t i = modStIdx * dim + modelLoads.size();
                   i < modStIdx * dim + dim; i++) {
                auto idx = i - modStIdx * dim;
                if (modExclMatrix[i]) {
                  auto store = modelStores[idx - modelLoads.size()];
                  if (store.addr().as<ObjRef<HWPtr>>() == modPtr)
                    goto is_mut_excl_stores_addr;
                }
              }
            }
            continue;
          is_mut_excl_stores_addr:
          }
          modelPortMeta.addr = actPtr;

          modelPortMeta.idxOffs = (adjAddr - baseAddr) / *getMinFact(modSt);

          // commit mapping now that we can't fail anymore
          triggerMapping.commit();
          usedModelPort[globIdx] = 1;
          part.writeSingle(adjAddr, fragAccessLen, unsigned(globIdx));
          if (part.isCovered(0, part.getLen()))
            break;
        }

        if (!part.isCovered(0, part.getLen()))
          return false;
      }

      if constexpr (std::is_same_v<RefT, MemStoreIRef>) {
        auto getModelPortPriorities = [&](size_t s) {
          return Range{partitions[s].frags}.tf(
              [](PortFrag frag) { return *frag.mapping; });
        };
        // for multiple stores, check that priority matches what's specified in
        // model. We greedily match in correct order, so if possible it should.
        // Thus just catch late here and fail if not.
        bool storePrioOK =
            IntRange{actualPorts.size()}.is_sorted([&](size_t lhs, size_t rhs) {
              // lowest prio model port of higher prio actual port
              // always has higher prio than
              // highest prio model port of lower prio actual port
              unsigned lowestPrioModPortOfHigherPrioActPort =
                  *getModelPortPriorities(lhs).max();
              unsigned highestPrioModPortOfLowerPrioActPort =
                  *getModelPortPriorities(rhs).min();
              return lowestPrioModPortOfHigherPrioActPort <
                     highestPrioModPortOfLowerPrioActPort;
            });
        if (!storePrioOK)
          return false;

        // Mask off unused ports: regenerate modelRangeEnable, mark only
        // actually used ports.
        PortPartition mask(mapping.repeatCount * modelPortWidth);
        // Also find totally unused model stores
        DynBitSet<SmallVec<uint64_t, 1>> modelStoreUsed(modelPorts.size());
        for (const auto globIdx : usedModelPort.setBitIdxs()) {
          uint32_t modStIdx = globIdx % modelPorts.size();
          auto &modSt = modelPorts[modStIdx];
          uint32_t repIdx = globIdx / modelPorts.size();

          auto adjModPortLen = mapping.modelRangeEnable.getNumCoveredBits(
              repIdx * modelPortWidth + modSt.base(), modSt.getLen());
          auto unadjAddr = repIdx * modelPortWidth + modSt.base();

          mask.writeSingle(unadjAddr, adjModPortLen, 1u);
          modelStoreUsed[modStIdx] = 1;
        }
        mapping.modelRangeEnable = std::move(mask);
        // Remove dependencies on totally unused store ports
        for (auto idx : modelStoreUsed.unsetBitIdxs()) {
          // clear matrix column
          auto dim = modelLoads.size() + modelStores.size();
          for (size_t i = idx + modelLoads.size(); i < (dim * dim); i += dim)
            modExclMatrix[i] = 0;
        }
      }
      return true;
    }

    void computeMappingCost() {
      // todo: stdcell info area when available
      double bitsCost = *model.getNumBits() * mapping.repeatCount;

      // simply assume bitcell cost scales linearily for extra accesses.
      uint32_t totalPortLen = 0;
      for (auto &ld : modelLoads)
        totalPortLen += ld.getLen();
      for (auto &st : modelStores)
        totalPortLen += st.getLen();

      bitsCost *= totalPortLen;
      bitsCost /= modelPortWidth;

      // add one for each port to avoid ties
      uint64_t portsCost =
          mapping.repeatCount * (modelLoads.size() + modelStores.size());

      // penalty on higher repeat count
      double decoderCost = 10 * mapping.repeatCount *
                           log2(double(*model.getNumBits()) / modelPortWidth);

      mapping.cost = bitsCost + portsCost + decoderCost;

      // reduce cost by 10% for each stage to account for improved timing
      // (todo: tune)
      auto modStages = modLoadPipelines.front().stages.size();
      for (unsigned i = 0; i < modStages; i++)
        mapping.cost *= 0.9;
    }

    template <typename RefT>
    HWValue getCombinedAddr(HWInstrBuilder build, RefT instr) {
      HWValue addr = nullref;
      auto min = getMinFact(instr);
      assert(min);
      // express address in terms of minimal factor's stride
      for (auto term : instr.terms()) {
        auto idx = term.getIdx();
        assert(term.getFact() % *min == 0);
        if (term.getFact() != min) {
          ConstantBuilder cbuild{build.ctx.getStore<Constant>()};
          idx =
              build.buildMul(idx, cbuild.val(32, term.getFact() / *min).get());
        }
        addr = addr ? build.buildAdd(addr, idx) : idx;
      }
      return addr;
    }

    template <typename RefT> uint32_t getCombinedMax(RefT instr) {
      uint32_t max = 0;
      auto min = getMinFact(instr);
      assert(min);
      for (auto term : instr.terms()) {
        assert(term.getFact() % *min == 0);
        max += (*term.getMax() * term.getFact()) / *min;
      }
      return max;
    }

    template <typename RefT>
    void applyPort(Context &ctx, uint32_t actLoadIdx, RefT actLoad,
                   PortPartition &part, uint32_t factor, auto &&connect,
                   auto &&connectReverse, auto &&getConnection,
                   OperandVec<HWValue> *outWires, HWValue &outSubIdx) {
      HWInstrBuilder build{ctx, actLoad};

      HWValue subIdx = nullref;
      auto addr = getCombinedAddr(build, actLoad);

      if (factor != 1) {
        subIdx = build.buildUMod(addr, ConstantRef::fromU32(factor));
        addr = build.buildUDiv(addr, ConstantRef::fromU32(factor));
      }

      uint32_t adjFragAddr = 0;
      for (auto &frag : part.frags) {
        auto idx = *frag.mapping;
        uint32_t repIdx;
        RefT modLoad;
        uint32_t modLoadIdx;
        HWValue portAddressInputEnable = nullref;

        if constexpr (std::is_same_v<RefT, MemLoadIRef>) {
          repIdx = idx / modelLoads.size();
          if (idx % modelLoads.size() == modelLoads.size())
            continue;
          modLoadIdx = idx % modelLoads.size();
          modLoad = modelLoads[modLoadIdx];
        } else {
          repIdx = idx / modelStores.size();
          if (idx % modelStores.size() == modelStores.size())
            continue;
          modLoadIdx = idx % modelStores.size();
          modLoad = modelStores[modLoadIdx];
        }

        // marked as unused
        if (repIdx == mapping.repeatCount)
          continue;
        auto &binding =
            mapping.boundPorts[modLoad.addr().template as<HWPtrRef>()][repIdx];

        // find port
        if (modLoad.en()) {
          HWValue en = ConstantRef::fromBool(true);
          if (actLoad.en())
            en = actLoad.en();
          assert(en.getNumBits() == 1);
          if (subIdx) {
            auto idx = frag.dstAddr / *getMinFact(actLoad);
            assert(idx ==
                       ((frag.dstAddr + frag.len - 1) / *getMinFact(actLoad)) &&
                   "frag overlaps multiple boundary?");
            en = build.buildAnd(en, build.buildICmp(subIdx,
                                                    ConstantRef::fromU32(idx),
                                                    BigInt::ICMP_EQ));
          }
          if (en != ConstantRef::fromBool(true))
            portAddressInputEnable = en;
          connect(en, modLoad.en().template as<WireRef>(), repIdx);
        }

        HWValue adjAddr = addr;
        if (config.virtualWidePorts) {
          // reconstruct shift information: if this actPort is larger than
          // can be implemented with this modPort and its repeat, there must
          // be supplemental ports. shift/offset to our fraction.
          uint32_t validBitsInModPort = 0;
          for (unsigned i = 0; i < mapping.repeatCount; i++)
            validBitsInModPort += mapping.modelRangeEnable.getNumCoveredBits(
                i * modelPortWidth + modLoad.base(), modLoad.getLen());
          assert(actLoad.getLen() % validBitsInModPort == 0);
          uint32_t multFact = actLoad.getLen() / validBitsInModPort;
          adjAddr = build.buildMul(adjAddr, ConstantRef::fromU32(multFact));
          adjAddr =
              build.buildAdd(adjAddr, ConstantRef::fromU32(binding.idxOffs));
        }

        if constexpr (std::is_same_v<RefT, MemLoadIRef>) {
          const auto &modPipe = modLoadPipelines[modLoadIdx];
          SmallDenseMap<ObjRef<Wire>, ObjRef<Wire>, 8> assignments;
          auto rv = PipelineAnalysis::isImplementableWithPipe(
              actLoadPipelines[actLoadIdx], modPipe, assignments);
          assert(rv && "should have passed during mapping");

          // Connect clock enables/resets mapped by isImplementableWithPipe
          for (auto [act, mod] : assignments) {
            auto modW = ctx.resolve(mod);
            HWValue actualVal;
            if (act)
              actualVal = ctx.resolve(act);
            else {
              assert(!modW.uses().empty());
              const OperandRef *use = modW.uses().find_if([](auto use) {
                return use.instr().isOpc(HW_FLIP_FLOP, HW_FLIP_FLOP_SRST);
              });
              assert(use);
              // if not present on actual, tie enables to 1, resets to 0.
              auto type = use->instr().as<FlipFlopIRef>().classifyUse(*use);
              actualVal = ConstantRef::fromBool(type == FlipFlopIRef::ENABLE);
            }
            connect(actualVal, modW, repIdx);
          }

          // // Extract load enable
          // if (!modLoadPipelines[modLoadIdx].stages.empty()) {
          //   auto ff = modLoadPipelines[modLoadIdx].stages.front().ff;
          //   auto val = ff.clkEnRaw();
          //   if (val != ConstantRef::fromBool(true))
          //     portAddressInputEnable = val;
          // }

          auto ldValPostPipe = ctx.resolve(modPipe.slice.wire);
          assert(modPipe.slice.addr == 0 &&
                 modPipe.slice.len == ldValPostPipe.getNumBits() && "todo");
          HWValue rdval = connectReverse(ldValPostPipe, repIdx);

          // unpack bits (some may be unused)
          // assumes frag starts at port boundary, maybe add src addr to
          // PortPartition?
          mapping.modelRangeEnable.forActiveRegions(
              repIdx * modelPortWidth + modLoad.base(), modLoad.getLen(),
              [&](uint32_t actAddr, uint32_t actLen) {
                auto val = build.buildSplice(rdval, actLen,
                                             actAddr - repIdx * modelPortWidth);
                assert(!val.is<ConstantRef>() && "oob 'x splice");
                (*outWires).emplace_back(val);
              });
        } else {
          HWValue wrval = actLoad.value();
          wrval = build.buildRepeat(wrval, factor);
          wrval = build.buildSplice(
              wrval, std::min(frag.len, *wrval.getNumBits()), adjFragAddr);
          // todo: remove assert
          assert(!wrval.is<ConstantRef>() ||
                 !wrval.as<ConstantRef>().allBitsUndef());
          connect(wrval, modLoad.value().template as<WireRef>(), repIdx);
        }

        // Connected address, possibly MUX'd by port enable if shared
        if (modLoad.terms().size() != 1)
          report_fatal_error(
              "not supported: model memory w/ multi-dimensional access");
        auto existingConn = getConnection(
            modLoad.terms().front().getIdx().template as<WireRef>(), repIdx);
        if (existingConn) {
          if (!portAddressInputEnable)
            report_fatal_error(
                "not supported: shared address on non-shared port");
          assert(!portAddressInputEnable.is<ConstantRef>());
          adjAddr =
              build.buildMux(portAddressInputEnable, adjAddr, existingConn);
        }
        connect(adjAddr,
                modLoad.terms().front().getIdx().template as<WireRef>(),
                repIdx);

        adjFragAddr += frag.len;
      }

      outSubIdx = subIdx;
    }

    void apply(Context &ctx) {
      HWInstrBuilder build{ctx};
      auto cell = HWInstrRef{model}.parentMod(ctx);
      assert(cell.isOpc(HW_STDCELL_DEF));

      AutoDebugInfoStack autoDbgInfo{ctx};
      for (auto nm :
           ctx.getCtx<HWDialectContext>().regNameInfo.getNames(actual.oref()))
        autoDbgInfo.addDebugInfo(false, std::string_view(nm));

      uint32_t numPorts = 0, numOutputs = 0;
      for (auto p : cell.ports()) {
        numOutputs += p.isOpc(HW_OUTPUT_REGISTER_DEF);
        numPorts++;
      }
      uint32_t numInputs = numPorts - numOutputs;

      SmallVec<RegisterValue, 16> instanceInputs(mapping.repeatCount *
                                                 numInputs);
      SmallVec<MutInstr<FatDynObjRef<>>, 16> instances;
      instances.reserve(mapping.repeatCount);
      for (unsigned i = 0; i < mapping.repeatCount; i++) {
        auto &instance = instances.emplace_back(ctx, HW_STDCELL_INSTANCE,
                                                numOutputs, 1 + numInputs);
        std::fill(instance.begin(), instance.end(), nullref);
        instance.other(0) = cell.mod();
      }

      SmallVec<ObjRef<Register>, 8> cellInputs(
          cell.ports()
              .filter([](auto p) { return p.isOpc(HW_INPUT_REGISTER_DEF); })
              .transform([](size_t, auto ir) { return ir.oref(); }));
      SmallVec<ObjRef<Register>, 4> cellOutputs(
          cell.ports()
              .filter([](auto p) { return p.isOpc(HW_OUTPUT_REGISTER_DEF); })
              .transform([](size_t, auto ir) { return ir.oref(); }));

      // Port reg -> I/O index map.
      // We should maybe cache this in module.
      auto makeMapPair = [](size_t i, auto elem) {
        return std::make_pair(elem, uint32_t(i));
      };
      SmallDenseMap<ObjRef<Register>, uint32_t> inputIdxMap(
          Range(cellInputs).transform(makeMapPair));
      SmallDenseMap<ObjRef<Register>, uint32_t> outputIdxMap(
          Range(cellOutputs).transform(makeMapPair));

      auto connectEn = [&](HWValue act, unsigned repIdx, LoadIRef ld,
                           WireVariable::EnableSignal sig) {
        auto reg = ld.reg();
        auto idx = inputIdxMap.find(reg).val();
        auto &inp = instanceInputs[repIdx * numInputs + idx];
        if (inp.getLen() == 0)
          inp = RegisterValue{
              ConstantBuilder{ctx.getStore<Constant>()}.zeroLike(reg),
              *reg.getNumBits()};
        auto old = inp.getRange(sig.addr, 1);
        old.defragmentValues(ctx); // normalize constants
        assert(old.frags.size() == 1 && old.frags.front().srcAddr == 0);
        auto oldVal = ctx.resolve(old.frags.front().ref).as<HWValue>();
        auto newV = build.buildCommutative(sig.polarity ? OP_OR : OP_AND,
                                           InitListRange{act, oldVal});
        inp.overwrite(newV, 0, sig.addr, 1);
      };

      // connect act to mod in instance #repIdx
      auto connect = [&](HWValue act, WireRef mod, unsigned repIdx) {
        // use connect enable for 1 bit signals. this is strictly more powerful,
        // so no problem running this on data signals in case those are 1 bit
        // too.
        if (mod.getNumBits() == 1) {
          // handle or/and for single bit signals, there might be something
          // like we && wmask[0]
          auto rv = WireVariable::connectEnSignal(
              {mod, 0, 1}, [&](LoadIRef ld, WireVariable::EnableSignal sig) {
                connectEn(act, repIdx, ld, sig);
              });
          if (!rv)
            report_fatal_error(
                "ill-formed model memory: {}\ncannot resolve 1-bit "
                "inputs, too complex enable logic?",
                HWInstrRef{model}.parentMod(ctx).mod()->name);
          return;
        }

        auto port = WireVariable::checkIsInputLookthru(mod);
        if (!port)
          report_fatal_error("expected port");
        auto idx = inputIdxMap.find(port->reg.oref()).val();
        auto &inp = instanceInputs[repIdx * numInputs + idx];
        if (inp.getLen() == 0)
          inp = RegisterValue{
              ConstantBuilder{ctx.getStore<Constant>()}.zeroLike(port->reg),
              *port->reg.getNumBits()};
        inp.overwrite(act, 0, port->addr,
                      std::min(*act.getNumBits(), port->len));
      };
      auto connectReverse = [&](WireRef mod, unsigned repIdx) -> WireRef {
        auto port = WireVariable::checkIsPort(mod, HW_OUTPUT_REGISTER_DEF);
        if (!port)
          report_fatal_error("expected port");
        auto idx = outputIdxMap.find(port.oref()).val();
        auto w = ctx.getStore<Wire>().create(*port.getNumBits());
        instances[repIdx].defs()[idx] = w;
        return w;
      };
      auto getConnection = [&](WireRef mod, unsigned repIdx) -> HWValue {
        auto port = WireVariable::checkIsInputLookthru(mod);
        if (!port)
          report_fatal_error("expected port");
        auto idx = inputIdxMap.find(port->reg.oref()).val();
        auto &inp = instanceInputs[repIdx * numInputs + idx];
        auto it = inp.getInsertIt(port->addr);
        if (it->dstAddr == port->addr && it->len == port->len &&
            it->srcAddr == 0)
          return ctx.resolve(it->ref);
        return nullref;
      };

      for (auto [actLoadIdx, part, actLoad] :
           Range{mapping.loadPartitions}.zip(actualLoads).enumerate().flat()) {
        build.setInsertPoint(actLoad);
        OperandVec<HWValue> wires{ctx, 1, part.frags.size()};
        wires.pushPlaceholderDefs();

        uint32_t factor = part.getLen() / *getMinFact(actLoad);
        // todo: lower score when factor is non pow2

        HWValue subIdx;
        applyPort(ctx, actLoadIdx, actLoad, part, factor, connect,
                  connectReverse, getConnection, &wires, subIdx);

        wires.others().do_reverse();
        auto val = build.buildConcat(std::move(wires));

        auto defWire = actLoad.def()->as<WireRef>();
        auto delay = modLoadPipelines.front().totalDelay;
        assert(Range{modLoadPipelines}.all([&](auto &stage) {
          return stage.totalDelay == delay;
        }) && "delay for all load ports in model must be equal");
        auto pipe = PipelineAnalysis::getOutPipeline(actLoad.value(), false);
        if (delay != 0) {
          defWire = pipe.stages[delay - 1].ff.q();
        }

        if (factor != 1) {
          if (delay != 0) {
            auto clk = pipe.stages.front().ff.clk();
            for (unsigned i = 0; i < delay; i++) {
              subIdx = build.buildFlipFlop(clk, subIdx,
                                           pipe.stages[i].ff.clkEnRaw());
            }
          }

          val = build.buildSplice(
              val, actLoad.getLen(), 0,
              AddressGenTerm{subIdx, actLoad.getLen(), factor});
        }

        defWire.replaceAllUsesWith(val);
      }

      for (auto [actStoreIdx, part, actStore] : Range{mapping.storePartitions}
                                                    .zip(actualStores)
                                                    .enumerate()
                                                    .flat()) {
        build.setInsertPoint(actStore);

        uint32_t factor = part.getLen() / *getMinFact(actStore);

        HWValue subIdx;
        applyPort(ctx, actStoreIdx, actStore, part, factor, connect,
                  connectReverse, getConnection, nullptr, subIdx);
      }

      // Flatten inputs
      for (auto [instIdx, inst] : Range{instances}.enumerate()) {
        for (auto [inpIdx, inp] : inst.others().drop_front().enumerate()) {
          auto &val = instanceInputs[instIdx * numInputs + inpIdx];
          if (val.getLen() == 0)
            continue;
          inp = val.get(build, false);
        }
      }

      for (auto [modTrigO, actTrigs] : mapping.boundTriggers) {
        auto modTrig = ctx.resolve(modTrigO);
        for (auto [repIdx, actTrigO] : Range{actTrigs}.enumerate().filter(
                 [](auto p) { return !!p.second; })) {
          auto instanceInputs = instances[repIdx].others().drop_front();
          auto actTrig = ctx.resolve(actTrigO);

          for (auto [actReg, modReg] :
               actTrig.iref().others().as<RegisterRef>().zip(
                   modTrig.iref().others().as<RegisterRef>())) {
            assert(modReg.iref().isOpc(HW_INPUT_REGISTER_DEF) &&
                   "expected input");
            auto modInputIdx = inputIdxMap.find(modReg).val();
            instanceInputs[modInputIdx] = build.buildLoad(actReg);
          }
        }
      }

      // build
      BlockRef block = actualLoads.empty()
                           ? actualStores.front().parentProc(ctx).block()
                           : actualLoads.front().parentProc(ctx).block();
      for (auto &inst : instances) {

        for (auto [i, def] : inst.defs().enumerate()) {
          if (def)
            continue;
          def = ctx.getStore<Wire>().create(
              *ctx.resolve(cellOutputs[i]).getNumBits());
        }
        for (auto [i, use] : inst.others().drop_front().enumerate()) {
          if (use)
            continue;
          // todo: manually iterate through unused ports and set disabled
          // rather than just blanket zero.
          use = ConstantBuilder{ctx.getStore<Constant>()}
                    .zero(*ctx.resolve(cellInputs[i]).getNumBits())
                    .get();
        }

        auto instr = inst.build();
        block.end().insertPrev(instr);
      }

      // Destroy manually
      for (auto store : actualStores)
        build.destroyInstr(store);
      for (auto load : actualLoads)
        build.destroyInstr(load);
      build.destroyInstr(actual);
    }
  };

  bool tryMap(MemoryMapper &mapper, uint32_t repeatCount) {
    mapper.mapping.repeatCount = repeatCount;
    mapper.mapping.boundPorts.clear();
    mapper.mapping.boundTriggers.clear();

    // ports can't be smaller than this, otherwise they wouldn't cover all
    // repeats/stripes and wouldn't be able to access all bits. We increase
    // their size here, apply later detects it and MUXes/DEMUXes back down.
    uint32_t canonicalModelWidth =
        mapper.mapping.repeatCount * mapper.modelPortWidth;

    uint32_t adjModelWidth =
        (canonicalModelWidth / mapper.actualPortsLCM) * mapper.actualPortsLCM;

    mapper.mapping.tgtAdjModelWidth = adjModelWidth;
    mapper.mapping.modelRangeEnable = PortPartition(canonicalModelWidth, 1u);

    if (!mapper.mapPorts(mapper.mapping.storePartitions, mapper.actualStores,
                         mapper.modelStores)) {
      return false;
    }

    if (!mapper.mapPorts(mapper.mapping.loadPartitions, mapper.actualLoads,
                         mapper.modelLoads)) {
      return false;
    }

    mapper.computeMappingCost();
    return true;
  }

  bool findBestAndMap(RegisterIRef actual) {
    std::optional<std::pair<ObjRef<Register>, MemoryMapping>> best =
        std::nullopt;

    auto printExclMatrix = [&](UnsizedBitSet<SmallVec<uint64_t, 1>> &mat,
                               uint32_t numRead, uint32_t numWrite) {
      DYNO_DBG({
        auto dim = numRead + numWrite;
        for (uint32_t i = 0; i < dim; i++) {
          std::print(dbgs(),
                     "{:c} port {:02d} excludes: ", (i < numRead ? 'r' : 'w'),
                     i);
          for (uint32_t j = 0; j < dim; j++) {
            if (i == j)
              dbgs() << '\\';
            else
              dbgs() << char(mat[i * dim + j] + '0');
          }
          dbgs() << "\n";
        }
      })
    };

    auto vis = [&](MemoryMapper &mapper) {
      DYNO_DBG({
        dumpInstr(actual, ctx);
        std::print(dbgs(), "mapping {}x {}, cost = {}\n",
                   mapper.mapping.repeatCount,
                   HWInstrRef{mapper.model}.parentMod(ctx).mod()->name,
                   mapper.mapping.cost);
        mapper.visualize(dbgs());
        std::print(dbgs(), "\n");
      })
    };

    // todo: prune search space based on score
    for (auto [front, modelCand] :
         Range{memStdCells}.resolve(ctx).mark_front()) {
      MemoryMapper mapper{ctx, config, actual, modelCand.iref()};

      if (mapper.actualPortsLCM == 0) {
        DYNO_DBG(dumpInstr(actual, ctx);
                 dbgs() << ": no read or no write ports, ROM todo\n");
        return false;
      }

      // if (front) {
      //   DYNO_DBG(std::print(dbgs(), "actual mem exclusion matrix\n"));
      //   printExclMatrix(mapper.actExclMatrix, mapper.actualLoads.size(),
      //                   mapper.actualStores.size());
      // }

      // DYNO_DBG(
      //     std::print(dbgs(), "candidate \"{}\" exclusion matrix\n",
      //                HWInstrRef{modelCand.iref()}.parentMod(ctx).mod()->name));
      // printExclMatrix(mapper.modExclMatrix, mapper.modelLoads.size(),
      //                 mapper.modelStores.size());

      uint32_t repCount = mapper.mapping.repeatCount;
      if (repCount > config.maxInitRepeatCount)
        continue;
      uint32_t maxRepCount = repCount * config.maxRepeatCountFactor;

      // fast path if heuristic repeat count correct
      if (tryMap(mapper, repCount)) {
        // vis();
        if (!best || mapper.mapping.cost < best->second.cost) {
          best.emplace(modelCand, std::move(mapper.mapping));
        }
        continue;
      }
      repCount += 1;

      // binary search
      while (repCount != maxRepCount) {
        uint32_t trial = (repCount + maxRepCount) / 2;
        if (tryMap(mapper, trial)) {
          maxRepCount = trial;
        } else {
          repCount = trial + 1;
        }
      }

      if (mapper.mapping.repeatCount != repCount) {
        auto rv = tryMap(mapper, repCount);
        if (!rv)
          continue;
      }

      // vis();
      if (!best || mapper.mapping.cost < best->second.cost) {
        best.emplace(modelCand, std::move(mapper.mapping));
      }
    }

    if (!best) {
      DYNO_DBG({
        std::print(dbgs(), "failed to map memory:\n");
        dumpInstr(actual, ctx);
        std::print(dbgs(), " loads:\n");
        for (auto memLoad : actual.memLoads()) {
          std::print(dbgs(), "  ");
          dumpInstr(memLoad, ctx);
        }
        std::print(dbgs(), " stores:\n");
        for (auto memStore : actual.memStores()) {
          std::print(dbgs(), "  ");
          dumpInstr(memStore, ctx);
        }
        std::print(dbgs(), "\n\n");
      })
      return false;
    }

    MemoryMapper mapper{ctx, config, actual, ctx.resolve(best->first).iref()};
    mapper.mapping = std::move(best->second);
    vis(mapper);
    mapper.apply(ctx);

    return true;
  }

  SmallVec<ObjRef<Register>, 16> memStdCells;

public:
  void runOnModule(ModuleIRef mod) {
    if (mod.isOpc(HW_STDCELL_DEF))
      return;
    for (auto reg : Vec<RegisterIRef>{mod.regs()}) {
      auto uses = reg.oref().uses();
      if (uses.empty())
        continue;
      if (!Range{uses}.all([](auto use) {
            // only consider well formed memories, aligned access and aligned
            // terms if multidimensional
            if (auto asLoad = use.instr().template dyn_as<MemLoadIRef>()) {
              if (auto f = getMinFact(asLoad); !f || asLoad.getLen() > *f)
                return false;
            } else if (auto asStore =
                           use.instr().template dyn_as<MemStoreIRef>()) {
              if (auto f = getMinFact(asStore); !f || asStore.getLen() > *f)
                return false;
            } else
              return false;
            return true;
          }))
        continue;
      findBestAndMap(reg);
    }
  }

  void findMemStdCells() {
    memStdCells.clear();
    for (auto mod : ctx.getStore<Module>()) {
      if (!mod.iref().isOpc(HW_STDCELL_DEF))
        continue;

      auto internal = mod.iref().internal_regs();
      if (internal.empty())
        continue;

      auto max = *internal.max([](RegisterIRef a, RegisterIRef b) {
        return *a.getNumBits() < *b.getNumBits();
      });

      if (max.oref().getNumUses() == 0)
        continue;
      if (!Range{max.oref().uses()}.all([](auto use) {
            return use.instr().isOpc(HW_MEM_LOAD, HW_MEM_STORE);
          }))
        continue;

      memStdCells.emplace_back(max.oref());
    }
  }

  void runWrapper(auto &&runFunc) {
    findMemStdCells();
    runFunc();
  }

  void runModule(ModuleIRef mod) {
    runWrapper([&] { runOnModule(mod); });
  }

  void run() {
    runWrapper([&] {
      for (auto mod : ctx.getCtx<HWDialectContext>().activeModules())
        runOnModule(mod.iref());
    });
  }

  static constexpr auto runFuncs =
      mk_tuple(&MemoryMappingPass::run, &MemoryMappingPass::runModule);

  explicit MemoryMappingPass(Context &ctx) : ctx(ctx) {}
  auto make(Context &ctx) { return MemoryMappingPass{ctx}; }
};
}; // namespace dyno
