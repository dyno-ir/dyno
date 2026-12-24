#pragma once

#if DYNO_ENABLE_TIMER
#include "support/Bits.h"
#include "support/MacroUtil.h"
#include "support/SmallVec.h"
#include <algorithm>
#include <array>
#include <atomic>
#include <cassert>
#include <chrono>
#include <cstdint>
#include <iosfwd>
#include <string_view>
#if defined(__x86_64__)
#include <x86intrin.h>
#endif
#if defined(__x86_64__) && defined(__linux__)
#define _DYNO_TIMER_PERF 1
#include <linux/perf_event.h>
#endif

#define DYNO_TIMER(...)                                                        \
  static constinit dyno::TimerSite DYNO_CAT(_timerSite, __LINE__){             \
      __PRETTY_FUNCTION__, __LINE__ __VA_OPT__(, ) __VA_ARGS__};               \
  dyno::TimerScope DYNO_CAT(_scopeTimer, __LINE__) {                           \
    DYNO_CAT(_timerSite, __LINE__)                                             \
  }

namespace dyno {

struct TimerClock {
  using SteadyClock = std::chrono::steady_clock;

#if defined(__x86_64__)
  static void start_fence() { _mm_lfence(); }

  static uint64_t start() {
    uint64_t stamp = __rdtsc();
    _mm_lfence();
    return stamp;
  }
  static uint64_t stop() {
    _mm_lfence();
    return __rdtsc();
  }
#else
  static void start_fence() {}

  static uint64_t start() {
    return SteadyClock::now().time_since_epoch().count();
  }
  static uint64_t stop() { return start(); }
#endif
};

enum class PerfFormat : uint8_t { PERCENT, IPC };

struct PerfEvent {
  const char *name;
  uint32_t type;
  uint64_t config;
  const PerfEvent *base = nullptr;
  PerfFormat format = PerfFormat::PERCENT;

  constexpr bool operator==(const PerfEvent &o) const {
    return type == o.type && config == o.config;
  }

#if _DYNO_TIMER_PERF
  static constexpr PerfEvent hw(const char *name, uint64_t id,
                                const PerfEvent *base = nullptr,
                                PerfFormat format = PerfFormat::PERCENT) {
    return {name, PERF_TYPE_HARDWARE, id, base, format};
  }
  static constexpr PerfEvent cacheMiss(const char *name, uint64_t cache) {
    return {name, PERF_TYPE_HW_CACHE,
            cache | PERF_COUNT_HW_CACHE_OP_READ << 8 |
                PERF_COUNT_HW_CACHE_RESULT_MISS << 16};
  }
  static constexpr PerfEvent raw(const char *name, uint64_t config) {
    return {name, PERF_TYPE_RAW, config};
  }
#endif
};

#if _DYNO_TIMER_PERF
struct PerfEvents {
  static constexpr PerfEvent instrs =
      PerfEvent::hw("instrs", PERF_COUNT_HW_INSTRUCTIONS);
  static constexpr PerfEvent cycles = PerfEvent::hw(
      "cycles", PERF_COUNT_HW_CPU_CYCLES, &instrs, PerfFormat::IPC);
  static constexpr PerfEvent branches =
      PerfEvent::hw("br", PERF_COUNT_HW_BRANCH_INSTRUCTIONS, &instrs);
  static constexpr PerfEvent branchMisses =
      PerfEvent::hw("br-miss", PERF_COUNT_HW_BRANCH_MISSES, &branches);
  static constexpr PerfEvent cacheRefs =
      PerfEvent::hw("cache-ref", PERF_COUNT_HW_CACHE_REFERENCES);
  static constexpr PerfEvent cacheMisses =
      PerfEvent::hw("cache-miss", PERF_COUNT_HW_CACHE_MISSES, &instrs);
  static constexpr PerfEvent l1dMisses =
      PerfEvent::cacheMiss("l1d-miss", PERF_COUNT_HW_CACHE_L1D);
  static constexpr PerfEvent l1iMisses =
      PerfEvent::cacheMiss("l1i-miss", PERF_COUNT_HW_CACHE_L1I);
  static constexpr PerfEvent dtlbMisses =
      PerfEvent::cacheMiss("dtlb-miss", PERF_COUNT_HW_CACHE_DTLB);
};

struct TimerConfig {
  static constexpr std::array events{
      PerfEvents::instrs, PerfEvents::cycles, PerfEvents::branches,
      PerfEvents::branchMisses, PerfEvents::cacheMisses};
};
#else
struct TimerConfig {
  static constexpr std::array<PerfEvent, 0> events{};
};
#endif

using PerfCounts = std::array<uint64_t, TimerConfig::events.size()>;

#if _DYNO_TIMER_PERF
class PerfCounter {
  static inline constinit perf_event_mmap_page emptyPage{};

  const volatile perf_event_mmap_page *page = &emptyPage;
  int error = 0;

public:
  void open(const PerfEvent &event);
  void close();

  uint64_t read() const {
    const volatile perf_event_mmap_page *page = this->page;
    uint32_t seq;
    uint64_t count;
    do {
      seq = __atomic_load_n(&page->lock, __ATOMIC_ACQUIRE);
      uint32_t index = page->index;
      count = uint64_t(page->offset);
      if (index)
        count +=
            sign_extend<uint64_t>(__rdpmc(int(index - 1)), page->pmc_width);
      __atomic_signal_fence(__ATOMIC_SEQ_CST);
    } while (__atomic_load_n(&page->lock, __ATOMIC_RELAXED) != seq);
    return count;
  }

  int getError() const { return error; }
};
#else
class PerfCounter {
public:
  void open(const PerfEvent &) {}
  void close() {}
  uint64_t read() const { return 0; }
  int getError() const { return 0; }
};
#endif

class PerfCounters {
  std::array<PerfCounter, TimerConfig::events.size()> counters;

public:
  void open();
  void close();

  PerfCounts read() const {
    PerfCounts counts;
    for (size_t i = 0; i < counters.size(); ++i)
      counts[i] = counters[i].read();
    return counts;
  }
  int getError(size_t i) const { return counters[i].getError(); }
};

class TimerSample {
public:
  static constexpr size_t numVals = 1 + TimerConfig::events.size();

private:
  std::array<uint64_t, numVals> vals{};

public:
  TimerSample() = default;
  TimerSample(uint64_t stamp, const PerfCounts &counts) {
    vals[0] = stamp;
    std::copy(counts.begin(), counts.end(), vals.begin() + 1);
  }

  static TimerSample start(const PerfCounters &counters) {
    TimerClock::start_fence();
    PerfCounts counts = counters.read();
    return {TimerClock::start(), counts};
  }
  static TimerSample stop(const PerfCounters &counters) {
    uint64_t stamp = TimerClock::stop();
    return {stamp, counters.read()};
  }

  uint64_t &operator[](size_t i) { return vals[i]; }
  uint64_t operator[](size_t i) const { return vals[i]; }
  uint64_t getStamp() const { return vals[0]; }
  uint64_t getCount(size_t event) const { return vals[1 + event]; }

  TimerSample &operator+=(const TimerSample &o) {
    for (size_t i = 0; i < numVals; ++i)
      vals[i] += o.vals[i];
    return *this;
  }
  friend TimerSample operator-(TimerSample a, const TimerSample &b) {
    for (size_t i = 0; i < numVals; ++i)
      a.vals[i] -= b.vals[i];
    return a;
  }

  TimerSample withoutOverhead(TimerSample overhead, uint64_t hits) const {
    for (size_t i = 0; i < numVals; ++i)
      overhead.vals[i] = std::min(vals[i], hits * overhead.vals[i]);
    return *this - overhead;
  }
};

class TimerSite {
  static constexpr uint32_t invalidIndex = ~0u;
  static inline constinit std::atomic<uint32_t> numSites = 0;

  const char *func;
  std::string_view scope;
  uint32_t line;
  std::atomic<uint32_t> index = invalidIndex;

public:
  constexpr TimerSite(const char *func, uint32_t line,
                      std::string_view scope = {})
      : func(func), scope(scope), line(line) {}

  uint32_t getIndex() {
    uint32_t cur = index.load(std::memory_order_relaxed);
    if (cur != invalidIndex) [[likely]]
      return cur;
    uint32_t fresh = numSites.fetch_add(1, std::memory_order_relaxed);
    if (index.compare_exchange_strong(cur, fresh, std::memory_order_relaxed))
      return fresh;
    return cur;
  }

  std::string_view getName() const;
  uint32_t getLine() const { return line; }
};

struct TimerStats {
  const TimerSite *site;
  uint64_t hits;
  double ns;
  TimerSample total;
};

class TimerRegistry {
  friend class TimerScope;
  using SteadyClock = TimerClock::SteadyClock;

  struct Entry {
    const TimerSite *site = nullptr;
    uint32_t depth = 0;
    uint64_t hits = 0;
    TimerSample total;
  };

  static inline constinit thread_local TimerRegistry *active = nullptr;

  Vec<Entry> entries;
  PerfCounters counters;
  SteadyClock::time_point wallStart;
  TimerSample begin;
  TimerSample total;
  double nsPerTick = 0;
  TimerSample overhead;
  double ticksPerScope = 0;
  bool running = false;

  [[gnu::cold]] void addEntry(const TimerSite &site, uint32_t index);

  Entry &getEntry(TimerSite &site) {
    uint32_t index = site.getIndex();
    if (index >= entries.size() || !entries[index].site) [[unlikely]]
      addEntry(site, index);
    return entries[index];
  }

  double measureNsPerTick() const;
  void measureOverhead();

public:
  TimerRegistry() = default;
  TimerRegistry(const TimerRegistry &) = delete;
  TimerRegistry &operator=(const TimerRegistry &) = delete;
  ~TimerRegistry() { assert(!running && "TimerRegistry not finalized"); }

  void init();
  void finalize();

  int getEventError(size_t i) const { return counters.getError(i); }

  TimerStats getTotal() const {
    assert(!running && "TimerRegistry not finalized");
    return {nullptr, 1, double(total.getStamp()) * nsPerTick, total};
  }

  double getOverheadNsPerHit() const {
    assert(!running && "TimerRegistry not finalized");
    return ticksPerScope * nsPerTick;
  }

  SmallVec<TimerStats, 16> getStats() const;
  void report(std::ostream &os) const;
};

class TimerScope {
  TimerSite &site;
  TimerRegistry *registry;
  TimerSample begin;

public:
  explicit TimerScope(TimerSite &site)
      : site(site), registry(TimerRegistry::active) {
    if (!registry)
      return;
    ++registry->getEntry(site).depth;
    begin = TimerSample::start(registry->counters);
  }
  TimerScope(const TimerScope &) = delete;
  TimerScope &operator=(const TimerScope &) = delete;

  ~TimerScope() {
    if (!registry || registry != TimerRegistry::active)
      return;
    TimerSample end = TimerSample::stop(registry->counters);
    TimerRegistry::Entry &entry = registry->getEntry(site);
    ++entry.hits;
    if (--entry.depth)
      return;
    entry.total += end - begin;
  }
};

} // namespace dyno
#else
#include <iosfwd>

#define DYNO_TIMER(...)

namespace dyno {

class TimerRegistry {
public:
  void init() {}
  void finalize() {}
  void report(std::ostream &) const {}
};

} // namespace dyno
#endif
