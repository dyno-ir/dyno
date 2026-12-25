#pragma once

#include "dyno/IDImpl.h"
#include "logic/passes/MultiGate.h"
#include "meta/MetaPassManager.h"

namespace dyno {

template <>
inline void registerDialectPasses<DIALECT_LOGIC>(PassRegistry &passRegistry) {
  passRegistry.registerPass<MultiGatePass>(DIALECT_LOGIC);
}

} // namespace dyno
