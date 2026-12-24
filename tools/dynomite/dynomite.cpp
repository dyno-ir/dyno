#include "dyno/CFG.h"
#include "dyno/Context.h"
#include "dyno/FatContext.h"
#include "dyno/HierBlockIterator.h"
#include "dyno/Parser.h"
#include "dynomite/DMTContext.h"
#include "dynomite/PrintParse.h"
#include "hw/HWContext.h"
#include "hw/HWTypeIDs.h"
#include "hw/PrintParse.h"
#include "hw/passes/HWDialectPasses.h"
#include "logic/LogicContext.h"
#include "logic/PrintParse.h"
#include "meta/MetaContext.h"
#include "meta/PassPipelineInterpreter.h"
#include "meta/PrintParse.h"
#include "op/OpContext.h"
#include "op/PrintParse.h"
#include "support/CmdLineArgs.h"
#include "support/ErrorRecovery.h"
#include "support/MMap.h"
#include "support/Timer.h"
#include "type/PrintParse.h"
#include "type/TypeContext.h"
#include <iostream>
#include <string>

using namespace dyno;

CmdLineArg<Vec<StringRef>> argFileName{
    std::nullopt, "input file", "Input Dyno-IR file(s) path.",
    CmdLineArgFlags::POSITIONAL | CmdLineArgFlags::MANDATORY |
        CmdLineArgFlags::MULTIPLE};

using DynomiteParser =
    Parser<CoreDialectParser, MetaDialectParser, TypeDialectParser,
           OpDialectParser, HWDialectParser, DMTDialectParser,
           LogicDialectParser>;

int main(int argc, char **argv) {
  CmdLineArgHandler cmdLineArgHandler;
  cmdLineArgHandler.registerArg(argFileName);
  cmdLineArgHandler.parse(argc, argv);

  SymbolStore symbols;
  FatContext ctx;
  ctx.add<CoreDialectContext>(&symbols);
  ctx.add<OpDialectContext>();
  ctx.add<DMTDialectContext>();
  ctx.add<LogicDialectContext>();
  ctx.add<HWDialectContext>();
  ctx.add<MetaDialectContext>();
  ctx.add<TypeDialectContext>();
  ctx.getCtx<TypeDialectContext>().baseTypeNames.registerDialect(
      DIALECT_HW, hw::hwTypeDialectTypeNames);

  DynomiteParser parser{ctx};
  BlockRef block = ctx.getCFG().createBlock();
  for (auto file : *argFileName) {
    std::string fileName{file.begin(), file.end()};
    MMap mmap{fileName};
    if (!mmap)
      report_fatal_error("failed to open file: {}", fileName);
    if (!parser.parse(mmap, fileName, block.end()))
      return 1;
  }

  BlockRef flowBlock = ctx.getCFG().createBlock();
  for (InstrRef instr : Range<StableBlockIterator>{block}.earlyincr()) {
    if (instr.getDialect() != DIALECT_META)
      continue;
    ctx.getCFG()[instr].erase();
    flowBlock.append(instr);
  }

  ctx.getCtx<DMTDialectContext>().problems = block;
  SmallVec<void *, 1> passCtorArgs{reinterpret_cast<void *>(&ctx)};
  FatDynObjRef<> arg = nullref;
  SmallVec<void *, 1> passRunArgs{reinterpret_cast<void *>(&arg)};
  MetaPassPipelineInterpreter pipeline{ctx, passCtorArgs};
  TimerRegistry timerRegistry;
  timerRegistry.init();
  bool success = pipeline.interpretPassPipeline(flowBlock, passRunArgs);
  timerRegistry.finalize();
  timerRegistry.report(std::cerr);
  return success ? 0 : 1;
}
