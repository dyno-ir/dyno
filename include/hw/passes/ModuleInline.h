#pragma once

#include "dyno/CFG.h"
#include "dyno/Context.h"
#include "dyno/DeepCopy.h"
#include "dyno/DestroyMap.h"
#include "dyno/HierBlockIterator.h"
#include "dyno/ObjMap.h"
#include "dyno/Pass.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/HWInstr.h"
#include "hw/IDs.h"
#include "hw/Instance.h"
#include "hw/Register.h"
#include "support/Debug.h"
namespace dyno {
class ModuleInlinePass : public Pass<ModuleInlinePass> {
  Context &ctx;
  DeepCopier copier;
  ObjMapVec<Module, bool> isTopModule;
  SmallVec<HWInstrRef, 32> worklist;

  void inlineInstance(InstanceIRef instance) {
    // copy module over (converting ports to regs)
    // replace port regs with module regs and delete
    ModuleIRef parentMod = instance.parentMod(ctx);
    auto modToInline = instance.mod().iref();

    auto &regNameInfo = ctx.getCtx<HWDialectContext>().regNameInfo;
    auto &regTypeInfo = ctx.getCtx<HWDialectContext>().regTypeInfo;
    auto &regResetValue = ctx.getCtx<HWDialectContext>().regResetValue;
    auto &sourceLocInfo = ctx.getCtx<CoreDialectContext>().instrSourceLocInfo;

    auto addNames = [&](RegisterRef srcReg, RegisterRef dstReg) {
      for (auto nm : regNameInfo.getNames(srcReg)) {
        auto instNm = instance.nameRaw();
        auto newNm = instNm ? (*instNm + '.' + nm) : nm;
        regNameInfo.addName(dstReg, newNm);
      };
    };
    auto addResetValue = [&](RegisterRef srcReg, RegisterRef dstReg) {
      if (regResetValue.inRange(srcReg) && regResetValue[srcReg]) {
        // for outputs give inner reset value priority, else parent.
        // todo: maybe diagnostic?
        if (!regResetValue.inRange(dstReg) || !regResetValue[dstReg] ||
            srcReg.iref().isOpc(HW_OUTPUT_REGISTER_DEF)) {
          auto val = regResetValue[srcReg];
          regResetValue.get_ensure(dstReg) = val;
        }
      }
    };
    StableBlockIterator regsIt{ctx.getCFG(), *parentMod.regs_end().pred()};

    unsigned portIndex = 0;
    // fixme: hack for lambda recursion
    CallableRef<bool(DeepCopier *, InstrRef, BlockRef_iterator<true>)>
        inlineHookF;
    auto inlineHook = [&](DeepCopier *self, InstrRef src,
                          BlockRef_iterator<true> dstIt) {
      if (src.isOpc(HW_PARAM_REGISTER_DEF, HW_INPUT_REGISTER_DEF,
                    HW_OUTPUT_REGISTER_DEF, HW_INOUT_REGISTER_DEF,
                    HW_REF_REGISTER_DEF)) {
        auto srcReg = src.as<RegisterIRef>().oref();
        auto portReg = instance.ports()[portIndex++];
        self->oldToNewMap.insert(srcReg, portReg);

        if (!modToInline.isOpc(HW_STDCELL_DEF))
          addNames(srcReg, portReg);
        addResetValue(srcReg, portReg);
        regTypeInfo.copyType(srcReg, portReg);
        sourceLocInfo.copyDebugInfo(srcReg.iref(), portReg.iref());
        return true;
      }
      if (src.isOpc(HW_REGISTER_DEF)) {
        HWInstrBuilder build{ctx};
        auto srcReg = src.as<RegisterIRef>().oref();
        build.setInsertPoint(std::next(regsIt).getBlockIter());
        auto reg = build.buildRegister(srcReg.getNumBits());
        regsIt = StableBlockIterator{ctx.getCFG(), reg.iref()};
        self->oldToNewMap.insert(src.def(0)->fat(), reg);

        addNames(srcReg, reg);
        addResetValue(srcReg, reg);
        regTypeInfo.copyType(srcReg, reg);
        sourceLocInfo.copyDebugInfo(src, reg.iref());
        if (srcReg->numBits.isReg()) {
          if (auto it = self->oldToNewMap.find(srcReg->numBits.getReg()))
            reg->numBits = it.val().as<RegisterRef>();
          else
            reg->numBits = nullopt;
        }
        return true;
      }
      if (src.isOpc(HW_TRIGGER_DEF)) {
        auto insert = std::next(regsIt).getBlockIter();
        self->copyInstr(src, insert);
        return true;
      }
      if (src.isOpc(HW_INSTANCE)) {
        auto instr = copier.copyInstr(src, dstIt);
        if (auto *name = instr.as<InstanceIRef>().nameRaw()) {
          *name = std::string(instance.as<InstanceIRef>().name()) + '.' + *name;
        }
        worklist.emplace_back(instr);
        return true;
      }

      auto instr = copier.copyInstr(src, dstIt, inlineHookF);
      for (auto def : instr.defs()) {
        if (!def->is<WireRef>())
          continue;
        if (auto reg = def->as<WireRef>()->numBits.reg())
          if (auto it = self->oldToNewMap.find(reg))
            def->as<WireRef>()->numBits = it.val().as<RegisterRef>();
      }

      return true;
    };
    inlineHookF = inlineHook;

    // todo: move
    copier.deepCopyInstrs(modToInline.block().begin(), instance.iter(ctx),
                          inlineHookF);
    HWInstrBuilder{ctx}.destroyInstr(instance);
  }

  DestroyMap<Module> destroyMap;
  void deleteRec(ModuleIRef ref) {
    if (!ctx.getStore<Instr>().exists(ref))
      return;
    for (auto use : ref.mod()->defUse.uses()) {
      deleteRec(HWInstrRef{use.instr()}.parentMod(ctx));
    }
    DYNO_DBG({
      if (!destroyMap.isMarked(ref.mod())) {
        dbgs() << "deleting module: \"";
        dbgs() << ref.mod()->name;
        dbgs() << "\"\n";
      }
    })
    destroyMap.mark(ref.mod());
  }

public:
  void run() {
    destroyMap.clear();
    destroyMap.resize(ctx.getStore<Module>().numIDs());
    worklist.clear();
    isTopModule.clear();
    isTopModule.resize(ctx.getStore<Module>().numIDs());

    for (auto mod : ctx.getCtx<HWDialectContext>().activeModules()) {
      if (mod.getNumUses() == 0) {
        isTopModule[mod] = 1;
      }
    }
    for (auto mod : ctx.getCtx<HWDialectContext>().activeModules()) {
      for (auto use : mod->defUse.uses()) {
        auto modUsed = HWInstrRef{use.instr()}.parentMod(ctx);
        if (isTopModule[modUsed.mod()]) {
          worklist.emplace_back(use.instr());
        }
      }
    }

    while (!worklist.empty()) {
      auto inst = worklist.pop_back_val();
      inlineInstance(inst);
    }

    for (auto mod : ctx.getCtx<HWDialectContext>().activeModules()) {
      if (!isTopModule[mod]) {
        deleteRec(mod.iref());
      }
    }
    HWInstrBuilder build{ctx};
    destroyMap.apply(ctx.getStore<Module>(),
                     [&](ModuleRef mod) { build.destroyInstr(mod.iref()); });
  }

  void runModule(ModuleIRef topModule) {
    destroyMap.clear();
    destroyMap.resize(ctx.getStore<Module>().numIDs());
    worklist.clear();
    isTopModule.clear();
    isTopModule.resize(ctx.getStore<Module>().numIDs());
    isTopModule[topModule.mod()] = 1;

    for (auto mod : ctx.getCtx<HWDialectContext>().activeModules()) {
      for (auto use : mod->defUse.uses()) {
        auto modUsed = HWInstrRef{use.instr()}.parentMod(ctx);
        if (modUsed == topModule) {
          worklist.emplace_back(use.instr());
        }
      }
    }
    while (!worklist.empty()) {
      auto inst = worklist.pop_back_val();
      inlineInstance(inst);
    }

    // don't delete other modules for explicit top module call
  }

  static constexpr auto runFuncs =
      mk_tuple(&ModuleInlinePass::runModule, &ModuleInlinePass::run);

public:
  auto make(Context &ctx) { return ModuleInlinePass(ctx); }
  explicit ModuleInlinePass(Context &ctx) : ctx(ctx), copier(ctx) {}
};
}; // namespace dyno
