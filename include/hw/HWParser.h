#pragma once

#include "logic/PrintParse.h"
#include "dyno/Context.h"
#include "dyno/Parser.h"
#include "hw/HWContext.h"
#include "hw/PrintParse.h"
#include "meta/PrintParse.h"
#include "op/PrintParse.h"
#include "type/PrintParse.h"

namespace dyno {

class HWParser
    : public Parser<CoreDialectParser, MetaDialectParser, TypeDialectParser,
                    OpDialectParser, HWDialectParser, LogicDialectParser> {
public:
  explicit HWParser(Context &ctx) : Parser(ctx) {}
};

}; // namespace dyno
