#pragma once

#include "dyno/Context.h"
#include "dyno/Instr.h"
#include "dyno/Obj.h"
#include <cstdint>

namespace dyno {

void dumpCtx(Context &ctx);
void dumpInstr(InstrRef instr);
void dumpInstr(InstrRef instr, Context &ctx);
void dumpInstr(InstrRef instr, Context &ctx, bool trailingNewline);
void dumpInstr(InstrRef instr, Context &ctx, bool trailingNewline,
               bool expandBlocks);
void dumpDeps(InstrRef instr);
void dumpDeps(InstrRef instr, unsigned maxDepth);
void dumpDeps(InstrRef instr, Context &ctx);
void dumpDeps(InstrRef instr, Context &ctx, unsigned depth);
void dumpDeps(FatDynObjRef<> ref, Context &ctx);
void dumpInstrByID(uint32_t id, Context &ctx);
void dumpDepsByID(uint32_t id, Context &ctx, unsigned maxDepth);
void dumpRegByID(uint32_t id, Context &ctx);
void dumpObj(FatDynObjRef<> obj);
void dumpBlock(BlockRef block, Context &ctx);
void dumpCtxToFile(Context &ctx, const char *path);

} // namespace dyno
