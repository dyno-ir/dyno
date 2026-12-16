#pragma once

#include "logic/LogicGraph.h"
#include "dyno/Context.h"
#include "dyno/DialectInfo.h"
#include "dyno/IDImpl.h"
#include "dyno/Obj.h"
namespace dyno {

class LogicDialectContext {
public:
  using LogicGraphStoreT = NewDeleteObjStore<LogicGraphObj>;
  Tuple<LogicGraphStoreT> stores;

  static constexpr DialectID dialect{DIALECT_LOGIC};

  template <typename T> auto &getStore();
  template <> auto &getStore<LogicGraphObj>() { return stores.get<0>(); }

private:
  using LogicGraphCopySignature = ObjTraits<typename LogicGraphStoreT::value_type>::FatRefT (
      LogicGraphStoreT::*)(FatObjRef<typename LogicGraphStoreT::value_type> &&);

public:
  // clang-format off
  std::array<CallableRef<FatDynObjRef<>(DynObjRef)>, 5> resolverMethods = {
    CallableRef<FatDynObjRef<>(DynObjRef)>{&std::get<0>(stores),
      BindMethod<&LogicGraphStoreT::resolveGeneric>::fv},
    CallableRef<FatDynObjRef<>(DynObjRef)>{},
    CallableRef<FatDynObjRef<>(DynObjRef)>{},
    CallableRef<FatDynObjRef<>(DynObjRef)>{},
    CallableRef<FatDynObjRef<>(DynObjRef)>{},
  };
  std::array<CallableRef<FatDynObjRef<>(FatDynObjRef<>)>, 5> copyMethods = {
    CallableRef<FatDynObjRef<>(FatDynObjRef<>)>{
        &std::get<0>(stores),
        &detail::castToSpecificRef<BindMethod<(LogicGraphCopySignature)&LogicGraphStoreT::create>::fv>},
    CallableRef<FatDynObjRef<>(FatDynObjRef<>)>{},
    CallableRef<FatDynObjRef<>(FatDynObjRef<>)>{},
    CallableRef<FatDynObjRef<>(FatDynObjRef<>)>{},
    CallableRef<FatDynObjRef<>(FatDynObjRef<>)>{},
  };
  std::array<CallableRef<void(FatDynObjRef<>)>, 5> destroyMethods = {
    CallableRef{&std::get<0>(stores),
        &detail::castToSpecificRef<BindMethod<&LogicGraphStoreT::destroy>::fv>},
    CallableRef<void(FatDynObjRef<>)>{},
    CallableRef<void(FatDynObjRef<>)>{},
    CallableRef<void(FatDynObjRef<>)>{},
    CallableRef<void(FatDynObjRef<>)>{},
  };
  // clang-format on

  void reset() { std::get<0>(stores).reset(); }
};

template <> struct DialectContext<DialectID{DIALECT_LOGIC}> {
  using t = LogicDialectContext;
};
}; // namespace dyno
