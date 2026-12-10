#include "dsl/DSLPrinter.h"
#include "support/CmdLineArgs.h"
#include "support/ErrorRecovery.h"
#include "support/MMap.h"
#include <algorithm>
#include <dsl/DSLContext.h>
#include <dsl/DSLParser.h>
#include <dsl/passes/Elaborate.h>
#include <hw/HWParser.h>
#include <meta/MetaContext.h>
#include <op/OpContext.h>
#include <sstream>

using namespace dyno;

CmdLineArg<std::string_view> argFileName{
    std::nullopt, "input file", "Input Dyno-DSL file path.",
    CmdLineArgFlags::POSITIONAL | CmdLineArgFlags::MANDATORY};

CmdLineArg<bool> argParseOnly{std::nullopt, "parse",
                              "Print parser IR without type elaboration.",
                              CmdLineArgFlags::NO_VALUE};

static void printElabError(Context &ctx, DynoLexer &lex, DSLTypeAnalysis &types,
                           const ElabError &error) {
  static constexpr const char *messages[] = {
      "unresolved monomorphic requirements or declaration dependencies",
      "invalid DSL type",
      "construct is not supported by type elaboration yet",
      "type mismatch",
      "infinite structural type",
      "cannot unify a generalized variable; instantiate it first",
      "unresolved monomorphic type",
      "unresolved monomorphic requirements or declaration dependencies",
      "unknown name",
      "duplicate definition",
      "invalid binding or parameter",
      "value is not callable",
      "unsupported operator operand types",
      "unknown struct member",
      "invalid field initializer or namespace member access",
      "value cannot be evaluated at compile time by the supported subset",
      "compile-time evaluation step limit exceeded",
      "unresolved monomorphic requirements or declaration dependencies",
      "construct is not valid in this IR pattern position",
      "a capture cannot be bound inside an alternative",
      "an opcode capture cannot be referenced",
      "ir_match needs at least one instruction",
      "an emitted instruction needs exactly one leading def(...)",
  };
  std::string message = messages[unsigned(error.kind)];
  if (error.member)
    message += ": " + error.member->data;
  if (error.lhs) {
    std::ostringstream text;
    DSLPrinter printer(ctx, text);
    types.printType(printer, error.lhs);
    if (error.rhs) {
      text << " vs ";
      types.printType(printer, error.rhs);
    }
    message += ": " + text.str();
  }
  if (error.origin) {
    auto locations =
        ctx.getCtx<CoreDialectContext>().instrSourceLocInfo.getSourceLocs(
            error.origin);
    for (auto loc : locations) {
      size_t start = 0;
      unsigned line = 1;
      while (start < lex.src.size() && line < loc.beginLine)
        if (lex.src[start++] == '\n')
          ++line;
      start = std::min(lex.src.size(), start + loc.beginCol - 1);
      size_t end =
          loc.beginLine == loc.endLine
              ? std::min(lex.src.size(), start + loc.endCol - loc.beginCol)
              : start;
      lex.printError(
          ParseError{Format{"{}", message}, start, end, loc.beginLine});
      return;
    }
  }
  std::cerr << lex.path << ": error: " << message << '\n';
}

int main(int argc, char **argv) {
  Context ctx;
  CoreDialectContext coreContext;
  OpDialectContext opContext;
  DSLDialectContext dslContext;
  MetaDialectContext metaContext;
  HWDialectContext hwContext;
  ctx.registerDialect(coreContext);
  ctx.registerDialect(opContext);
  ctx.registerDialect(dslContext);
  ctx.registerDialect(metaContext);
  ctx.registerDialect(hwContext);

  CmdLineArgHandler cmdLineArgHandler;
  cmdLineArgHandler.registerArg(argFileName);
  cmdLineArgHandler.registerArg(argParseOnly);
  cmdLineArgHandler.parse(argc, argv);

  std::string fileName{*argFileName};
  MMap mmap{fileName};
  if (!mmap)
    report_fatal_error("failed to open file: {}", fileName);

  DynoLexer lex(ctx.getDialectInfos(), mmap, std::move(fileName));
  HWParser irParser(ctx);
  DSLParser parser(ctx, lex, irParser);
  auto res = parser.parse();
  if (!res) {
    lex.printError(res.error());
    return 1;
  }

  if (!*argParseOnly) {
    ElaboratePass elaborate(ctx);
    auto result = elaborate.run(res->as<BlockRef>());
    if (!result) {
      printElabError(ctx, lex, elaborate.getTypeAnalysis(), result.error());
      return 1;
    }
  }

  DSLPrinter printer(ctx, std::cout);
  printer.printBlock(res->as<BlockRef>());
}
