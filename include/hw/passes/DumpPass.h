#pragma once

#include "dyno/Context.h"
#include "dyno/InstrPrinter.h"
#include "dyno/Obj.h"
#include "dyno/Pass.h"
#include "hw/HWPrinter.h"
#include <fstream>
namespace dyno {
class DumpPass : public Pass<DumpPass> {
  Context &ctx;

public:
#define CONFIG_STRUCT_LAMBDA(FIELD, ENUM)                                      \
  FIELD(std::string, path, "/dev/stdout")
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

  void run() {
    std::ofstream str{config.path};
    // todo: generic printer
    HWPrinter print{str};
    print.printCtx(ctx);
  }
  void runInstr(InstrRef instr) {
    std::ofstream str{config.path};
    // todo: generic printer
    HWPrinter print{str};
    print.printInstr(instr, ctx);
  }
  void runObject(FatDynObjRef<> obj) {
    std::ofstream str{config.path};
    // todo: generic printer
    HWPrinter print{str};
    print.printDefOrUse(obj, false);
    str << "\n";
  }

  static constexpr auto runFuncs = mk_tuple(
      &DumpPass::runInstr, &DumpPass::runObject, &DumpPass::run);

  explicit DumpPass(Context &ctx) : ctx(ctx) {}
  static DumpPass make(Context &ctx) { return DumpPass(ctx); }
};
}; // namespace dyno
