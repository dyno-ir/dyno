#include "logic/NPNLib.h"
#include "support/Bits.h"
#include "support/CmdLineArgs.h"
#include "support/DynBitSet.h"
#include "support/SmallVec.h"
#include "support/TruthTable.h"
#include <cstdint>
#include <fstream>
#include <print>

using namespace dyno;

static CmdLineArg<std::string_view> argOutFile{
    std::nullopt, "out", "Output NPNLib.inc file path.",
    CmdLineArgFlags::POSITIONAL | CmdLineArgFlags::MANDATORY};

static constexpr unsigned NumVars = NPNLib::NumVars;
static constexpr size_t NumEntries = NPNLib::NumEntries;
using entry_t = NPNLib::entry_t;
using canon_t = NPNLib::canon_t;

struct NPNTables {
  Vec<entry_t> entries;
  Vec<canon_t> classes;
};

static NPNTables buildTables() {
  NPNTables res{Vec<entry_t>(NumEntries, 0), Vec<canon_t>()};
  DynBitSet<Vec<uint64_t>> done(NumEntries);
  for (size_t idx = 0; idx < NumEntries; ++idx) {
    if (done.get(idx))
      continue;
    unsigned classIdx = res.classes.size();
    TruthTable seed = TruthTable(idx << 1).replicate(NumVars);
    TruthTable canon = NPNMatch::canonicalize(seed, NumVars).canon;
    res.classes.emplace_back(canon.raw(NumVars));
    NPNTransform::forEach(
        canon, NumVars, [&](TruthTable member, const NPNTransform &t) {
          if (bit_select(member.raw(), 0))
            return;
          size_t memberIdx = NPNLib::entryIdx(member);
          if (done.get(memberIdx))
            return;
          done.set(memberIdx);
          res.entries[memberIdx] = NPNLib::packEntry({t, classIdx});
        });
  }
  return res;
}

static bool verifyTables(const NPNTables &tables) {
  for (size_t idx = 0; idx < NumEntries; ++idx) {
    TruthTable tt = TruthTable(idx << 1).replicate(NumVars);
    NPNLib::Match match = NPNLib::unpackEntry(tables.entries[idx]);
    TruthTable canon =
        TruthTable(tables.classes[match.classIdx]).replicate(NumVars);
    if (match.transform.apply(canon, NumVars) != tt)
      return false;
  }
  return true;
}

template <typename T>
static void writeSection(std::ostream &os, std::string_view guard,
                         const SmallVecImpl<T> &values) {
  os << std::format("#ifdef {}\n", guard);
  constexpr unsigned ValuesPerLine = 8;
  for (size_t idx = 0; idx < values.size(); ++idx) {
    bool lineEnd = (idx + 1) % ValuesPerLine == 0 || idx + 1 == values.size();
    os << std::format("0x{:0{}x},{}", values[idx], 2 * sizeof(T),
                      lineEnd ? '\n' : ' ');
  }
  os << "#endif\n";
}

int main(int argc, char **argv) {
  CmdLineArgHandler cmdLineArgHandler;
  cmdLineArgHandler.registerArg(argOutFile);
  cmdLineArgHandler.parse(argc, argv);

  NPNTables tables = buildTables();
  if (tables.classes.size() != NPNLib::NumClasses)
    report_fatal_error("expected {} NPN classes, found {}", NPNLib::NumClasses,
                       tables.classes.size());
  if (!verifyTables(tables))
    report_fatal_error("NPN table verification failed");
  std::ofstream os{std::string(*argOutFile)};
  if (!os)
    report_fatal_error("cannot open {}", *argOutFile);
  writeSection(os, "NPNLIB_ENTRIES", tables.entries);
  writeSection(os, "NPNLIB_CLASSES", tables.classes);
  std::println("{} NPN classes for {} vars, {} entries", tables.classes.size(),
               NumVars, tables.entries.size());
  return 0;
}
