#include "support/Timer.h"

#if DYNO_ENABLE_TIMER
#include "support/Ranges.h"
#include "support/TablePrinter.h"
#include "support/Tokenizer.h"
#include "support/Utility.h"
#include <cerrno>
#include <cstring>
#include <format>
#include <ostream>
#include <string>
#if _DYNO_TIMER_PERF
#include <sys/mman.h>
#include <sys/syscall.h>
#include <unistd.h>
#endif

namespace dyno {

#if _DYNO_TIMER_PERF
static size_t getPageSize() { return size_t(sysconf(_SC_PAGESIZE)); }

void PerfCounter::open(const PerfEvent &event) {
  perf_event_attr attr{};
  attr.type = event.type;
  attr.size = sizeof(attr);
  attr.config = event.config;
  attr.pinned = 1;
  attr.exclude_kernel = 1;
  attr.exclude_hv = 1;
  int fd =
      int(syscall(SYS_perf_event_open, &attr, 0, -1, -1, PERF_FLAG_FD_CLOEXEC));
  if (fd < 0) {
    error = errno;
    return;
  }
  void *mem = mmap(nullptr, getPageSize(), PROT_READ, MAP_SHARED, fd, 0);
  error = mem == MAP_FAILED ? errno : 0;
  ::close(fd);
  if (error)
    return;
  page = static_cast<const volatile perf_event_mmap_page *>(mem);
  if (!page->cap_user_rdpmc || !page->index) {
    error = page->cap_user_rdpmc ? EBUSY : ENOTSUP;
    close();
  }
}

void PerfCounter::close() {
  if (page == &emptyPage)
    return;
  munmap(const_cast<perf_event_mmap_page *>(page), getPageSize());
  page = &emptyPage;
}
#endif

void PerfCounters::open() {
  for (size_t i = 0; i < counters.size(); ++i)
    counters[i].open(TimerConfig::events[i]);
}

void PerfCounters::close() {
  for (PerfCounter &counter : counters)
    counter.close();
}

static std::string_view getFuncName(std::string_view pretty) {
  for (std::string_view name : Tokenizer{pretty}) {
    size_t end = name.find('(');
    if (end == 0 || end == std::string_view::npos)
      continue;
    name = name.substr(0, end);
    while (name.starts_with('*') || name.starts_with('&'))
      name.remove_prefix(1);
    if (name.starts_with("dyno::"))
      name.remove_prefix(6);
    return name;
  }
  return pretty;
}

std::string_view TimerSite::getName() const {
  return scope.empty() ? getFuncName(func) : scope;
}

void TimerRegistry::addEntry(const TimerSite &site, uint32_t index) {
  if (index >= entries.size())
    entries.resize(index + 1);
  entries[index].site = &site;
}

double TimerRegistry::measureNsPerTick() const {
  std::chrono::duration<double, std::nano> wall =
      SteadyClock::now() - wallStart;
  uint64_t stamp = TimerClock::stop() - begin.getStamp();
  return wall.count() / double(stamp);
}

static uint64_t getTypicalMean(Vec<uint64_t> &vals) {
  std::sort(vals.begin(), vals.end());
  uint64_t maxVal = 2 * vals[vals.size() / 2];
  uint64_t sum = 0;
  unsigned numKept = 0;
  for (; numKept < vals.size() && vals[numKept] <= maxVal; ++numKept)
    sum += vals[numKept];
  return (sum + numKept / 2) / numKept;
}

static constinit TimerSite calibrationSite{"calibration", 0};

[[gnu::noinline]] static void runEmptyScope() {
  TimerScope scope{calibrationSite};
}

void TimerRegistry::measureOverhead() {
  constexpr unsigned numBatches = 256;
  constexpr unsigned batchSize = 16;
  Vec<TimerSample> samples(reserve_tag, numBatches);
  Vec<uint64_t> vals(reserve_tag, numBatches);
  for (unsigned i = 0; i < numBatches; ++i) {
    getEntry(calibrationSite).total = {};
    uint64_t start = TimerClock::start();
    for (unsigned j = 0; j < batchSize; ++j)
      runEmptyScope();
    vals.push_back(TimerClock::stop() - start);
    samples.push_back(getEntry(calibrationSite).total);
  }
  getEntry(calibrationSite).hits = 0;

  ticksPerScope = double(getTypicalMean(vals)) / batchSize;
  for (size_t i = 0; i < TimerSample::numVals; ++i) {
    vals.clear();
    for (const TimerSample &sample : samples)
      vals.push_back(sample[i]);
    overhead[i] = (getTypicalMean(vals) + batchSize / 2) / batchSize;
  }
}

static constexpr size_t getBaseIndex(const PerfEvent &event) {
  constexpr auto &events = TimerConfig::events;
  if (!event.base)
    return events.size();
  return size_t(std::find(events.begin(), events.end(), *event.base) -
                events.begin());
}

static std::string getEventHeader(const PerfEvent &event) {
  size_t base = getBaseIndex(event);
  if (base == TimerConfig::events.size())
    return std::format("{}/hit", event.name);
  switch (event.format) {
  case PerfFormat::PERCENT:
    return std::format("{}/{}", event.name, TimerConfig::events[base].name);
  case PerfFormat::IPC:
    return "IPC";
  }
  dyno_unreachable("invalid PerfFormat");
}

static std::string formatNumber(double val, unsigned precision) {
  std::string str = std::format("{:.{}f}", val, precision);
  for (size_t pos = std::min(str.find('.'), str.size()); pos > 3; pos -= 3)
    str.insert(pos - 3, 1, '\'');
  return str;
}

static std::string formatEvent(const TimerRegistry &registry,
                               const TimerStats &row, size_t event) {
  if (registry.getEventError(event))
    return "-";
  double count = double(row.total.getCount(event));
  size_t base = getBaseIndex(TimerConfig::events[event]);
  if (base == TimerConfig::events.size())
    return formatNumber(count / double(row.hits), 1);
  double baseCount = double(row.total.getCount(base));
  if (registry.getEventError(base) || !baseCount)
    return "-";
  switch (TimerConfig::events[event].format) {
  case PerfFormat::PERCENT:
    return std::format("{:.2f}%", 100 * count / baseCount);
  case PerfFormat::IPC:
    return count ? std::format("{:.2f}", baseCount / count) : "-";
  }
  dyno_unreachable("invalid PerfFormat");
}

void TimerRegistry::init() {
  assert(!running && "TimerRegistry already initialized");
  assert(!active && "TimerRegistry already set on thread");
  entries.clear();
  counters.open();
  wallStart = SteadyClock::now();
  begin = TimerSample::start(counters);
  running = true;
  active = this;
}

void TimerRegistry::finalize() {
  assert(active == this && "TimerRegistry not initialized on thread");
  total = TimerSample::stop(counters) - begin;
  measureOverhead();
  active = nullptr;
  nsPerTick = measureNsPerTick();
  counters.close();
  running = false;
}

SmallVec<TimerStats, 16> TimerRegistry::getStats() const {
  assert(!running && "TimerRegistry not finalized");
  SmallVec<TimerStats, 16> stats;
  for (const Entry &entry : entries) {
    if (!entry.hits)
      continue;
    TimerSample total = entry.total.withoutOverhead(overhead, entry.hits);
    stats.push_back(
        {entry.site, entry.hits, double(total.getStamp()) * nsPerTick, total});
  }
  std::sort(
      stats.begin(), stats.end(),
      [](const TimerStats &a, const TimerStats &b) { return a.ns > b.ns; });
  return stats;
}

void TimerRegistry::report(std::ostream &os) const {
  SmallVec<TimerStats, 16> stats = getStats();
  if (stats.empty())
    return;

  constexpr auto &events = TimerConfig::events;
  for (size_t i = 0; i < events.size(); ++i)
    if (int error = getEventError(i))
      os << std::format("perf event '{}' unavailable: {}\n", events[i].name,
                        std::strerror(error));

  TablePrinter table;
  TableRow &header = table.addRow();
  for (const char *name : {"SCOPE", "total [ms]", "hits", "ns/hit"})
    header.emplace_back(name);
  for (const PerfEvent &event : events)
    header.push_back(getEventHeader(event));

  auto addRow = [&](std::string_view name, double ns,
                    uint64_t hits) -> TableRow & {
    TableRow &row = table.addRow();
    row.emplace_back(name);
    row.push_back(formatNumber(ns / 1e6, 3));
    row.push_back(formatNumber(double(hits), 0));
    row.push_back(formatNumber(ns / double(hits), 1));
    return row;
  };
  auto addStats = [&](std::string_view name, const TimerStats &stat) {
    TableRow &row = addRow(name, stat.ns, stat.hits);
    for (size_t i = 0; i < events.size(); ++i)
      row.push_back(formatEvent(*this, stat, i));
  };

  uint64_t totalHits = 0;
  for (const TimerStats &stat : stats) {
    std::string_view name = stat.site->getName();
    bool isUnique = Range{stats}.count_if([&](const TimerStats &other) {
      return other.site->getName() == name;
    }) == 1;
    addStats(isUnique ? std::string(name)
                      : std::format("{}:{}", name, stat.site->getLine()),
             stat);
    totalHits += stat.hits;
  }
  addRow("overhead", double(totalHits) * getOverheadNsPerHit(), totalHits);
  addStats("total", getTotal());
  table.print(os);
}

} // namespace dyno
#endif
