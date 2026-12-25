#pragma once
#include "dyno/Constant.h"
#include "dyno/Context.h"
#include "dyno/Obj.h"
#include "dyno/Pass.h"
#include "hw/HWAbstraction.h"
#include "hw/HWContext.h"
#include "hw/HWInstr.h"
#include "hw/IDs.h"
#include "hw/LUT.h"
#include "logic/IDs.h"
#include "logic/LogicContext.h"
#include "logic/LogicGraph.h"
#include "support/Debug.h"
#include "support/DynBitSet.h"
#include "support/ErrorRecovery.h"
#include "support/MMap.h"
#include "support/SmallVec.h"
#include "support/TemplateUtil.h"
#include "support/Tokenizer.h"
#include "support/Tuple.h"
#include "support/Utility.h"
#include <algorithm>
#include <fstream>
#include <regex>
#include <type_traits>

#ifdef DYNO_USE_ABC
#include "base/main/abcapis.h"
#include "misc/util/abc_global.h"
#endif

namespace dyno {

class BLIF_Printer {
  Context &ctx [[maybe_unused]];
  std::ostream &os;

  std::string getName(LogicBitRef bit) const {
    return "n" + std::to_string(bit.nonInverted().getObjID());
  }

  void printAnd(LogicBitRef out, LogicBitRef in1, LogicBitRef in2) {
    os << ".names " << getName(in1) << " " << getName(in2) << " "
       << getName(out) << "\n";
    char c1 = in1.invert() ? '0' : '1';
    char c2 = in2.invert() ? '0' : '1';
    os << c1 << c2 << " 1\n";
  }

  void printBuf(LogicBitRef in, StringRef outName) {
    auto node = in.nonInverted();
    if (node.idx() == 0) {
      os << ".names " << outName << "\n";
      os << (in.invert() ? "1" : "0") << "\n";
      return;
    }
    os << ".names " << getName(in) << " " << outName << "\n";
    char c = in.invert() ? '0' : '1';
    os << c << " 1\n";
  }

public:
  void print(LogicGraphRef graphObj, StringRef modelName = "mymodel") {
    auto &graph = graphObj->graph;

    os << ".model " << modelName << "\n";

    os << ".inputs";
    for (auto bit : graphObj.inputBits())
      os << " " << getName(bit);
    os << "\n";

    os << ".outputs";
    for (auto [i, bit] : graphObj.outputBits().enumerate())
      os << " o" << i;
    os << "\n";

    for (auto instr : graph.block()) {
      auto node = instr.def(0).as<LogicBitRef>();
      printAnd(node, instr.other(0).as<LogicBitRef>(),
               instr.other(1).as<LogicBitRef>());
    }

    for (auto [outIdx, bit] : graphObj.outputBits().enumerate())
      printBuf(bit, "o" + std::to_string(outIdx));

    os << ".end\n";
  }

  BLIF_Printer(Context &ctx, std::ostream &os) : ctx(ctx), os(os) {}
};

class BLIF_Parser {
  Context &ctx;
  StringRef raw;

public:
  BLIF_Parser(Context &ctx, StringRef raw) : ctx(ctx), raw(raw) {}

  void parse(LogicGraphRef graphObj) {
    std::string_view line;
    TwoLevelMap<SSOStringRef, HWValue> names;
    TwoLevelMap<SSOStringRef, ModuleRef> modules;

    for (auto mod : ctx.getStore<Module>()) {
      modules[SSOStringRef(mod->name.data(), mod->name.length())] = mod;
    }

    HWInstrBuilder build{ctx};
    auto outputInstrs = graphObj.outputInstrs();
    InstrRef firstOutputInstr{nullref};
    if (outputInstrs.begin() != outputInstrs.end())
      firstOutputInstr = *outputInstrs.begin();
    auto outputPorts = outputInstrs
                           .tf([](LogicGraphOutputIRef out) {
                             return IntRange(out.getNumBits())
                                 .transform([out](size_t, auto) {
                                   return InstrRef{out};
                                 });
                           })
                           .subranges();
    auto inputPorts = graphObj.inputInstrs()
                          .tf([](LogicGraphInputIRef in) {
                            return in.defs();
                          })
                          .subranges();

    Tokenizer tok{raw, "\n\0"};
    auto tokIt = tok.begin();
    auto getLine = [&]() -> std::string_view {
      if (tokIt == tok.end())
        return std::string_view();
      return *tokIt++;
    };

    while (line = getLine(), !line.empty()) {
      while (line.ends_with('\\')) {
        auto next = getLine();
        line =
            std::string_view{line.data(), uint32_t(next.end() - line.begin())};
      }
      if (line.empty() || line.starts_with("#") || line.starts_with(".end"))
        continue;
      if (line.starts_with(".inputs")) {
        auto lineTok = Tokenizer{line, " \n\\\t"};
        for (auto [tok, def] : Range{lineTok}.drop_front().zip(inputPorts)) {
          auto defI = def.instr();
          auto inputVal = LogicGraphInputIRef{defI}.val();
          build.setInsertPoint(defI);
          names.insert(std::make_pair(
              tok, build.buildSplice(inputVal, 1, def.getNum())));
        }
      }
      if (line.starts_with(".outputs")) {
        SmallVec<HWValue, 4> outputBitArr;
        InstrRef lastDefI = nullref;

        auto makeConcat = [&]() {
          std::reverse(outputBitArr.begin(), outputBitArr.end());
          auto newVal = build.buildConcat(outputBitArr);
          assert(lastDefI.def(0)->as<WireRef>()->numBits ==
                 outputBitArr.size());
          lastDefI.def(0)->as<WireRef>().replaceAllUsesWith(newVal);
          outputBitArr.clear();
        };
        auto lineTok = Tokenizer{line, " \n\\\t"};
        for (auto [tok, defI] : Range{lineTok}.drop_front().zip(outputPorts)) {
          if (lastDefI.getObjID() != defI.getObjID()) {
            if (lastDefI)
              makeConcat();
            lastDefI = defI;
            build.setInsertPoint(defI);
          }

          assert(defI.isOpc(LOGIC_GRAPH_OUTPUT));
          auto wire = ctx.getStore<Wire>().create(1);
          outputBitArr.emplace_back(wire);

          names.insert(std::make_pair(tok, wire));
        }
        makeConcat();
        assert(outputBitArr.size() == 0);
      }

      if (line.starts_with(".gate")) {
        assert(firstOutputInstr);
        build.setInsertPoint(
            HWInstrRef{firstOutputInstr}.parentBlock(ctx).end());

        SmallVec<WireRef, 4> defs;
        SmallVec<WireRef, 8> uses;

        ModuleRef mod = nullref;
        Optional<unsigned> constVal = nullopt;
        auto lineTok = Tokenizer{line, " \n\\\t"};
        for (auto [i, tok] : Range{lineTok}.drop_front().enumerate()) {
          if (i == 0) {
            if (tok == "_const0_")
              constVal = 0;
            else if (tok == "_const1_")
              constVal = 1;
            else
              mod = modules.find(tok)->second;
            continue;
          }
          auto eqIdx = tok.find('=');
          if (eqIdx == std::string_view::npos)
            report_fatal_error("BLIF format");
          auto tokStr =
              StringRef(tok.data() + eqIdx + 1, tok.data() + tok.size());
          auto wire = names.find(tokStr);

          if (constVal) {
            assert(i == 1);
            if (wire == names.end()) {
              names.insert(tokStr, ConstantRef::fromBool(*constVal));
            } else {
              if (auto asConst = wire->second.dyn_as<ConstantRef>()) {
                if (asConst != ConstantRef::fromBool(*constVal))
                  report_fatal_error("contradictory BLIF constant value");

              } else {
                wire->second.as<WireRef>().replaceAllUsesWith(
                    ConstantRef::fromBool(*constVal));
                ctx.getStore<Wire>().destroy(wire->second.as<WireRef>());
                wire->second = ConstantRef::fromBool(*constVal);
              }
            }
          } else if (wire == names.end()) {
            wire = names.insert(tokStr, ctx.getStore<Wire>().create(1));
          }

          if (mod) {
            if (mod->ports[i - 1].portType.is(HW_INPUT_REGISTER_DEF,
                                              HW_PARAM_REGISTER_DEF))
              uses.emplace_back(wire->second);
            else if (mod->ports[i - 1].portType.is(HW_OUTPUT_REGISTER_DEF))
              defs.emplace_back(wire->second);
            else
              dyno_unreachable("unexpected port type");
          }
        }
        if (mod) {
          auto ib = build.buildInstrRaw(HW_STDCELL_INSTANCE,
                                        1 + defs.size() + uses.size());
          ib.addRefs(defs).other().addRef(mod).addRefs(uses);
        }
      }
      if (line.starts_with(".names")) {
        auto iosRange = Tokenizer{line, " \t\n\\"};
        SmallVec<std::string_view, 2> ios(Range{iosRange}.drop_front());

        auto inputIdents = Range{ios}.subrange(0, ios.size() - 1);
        if (inputIdents.size() > 28)
          // maybe use a different lowering
          report_fatal_error("BLIF too many inputs for LUT");
        auto outputIdent = ios.back();
        BigInt lut;

        // Constant assignment
        if (inputIdents.size() == 0) {
          line = getLine();
          auto lineRange = Tokenizer{line, " \t\n\\"};
          SmallVec<std::string_view, 1> parts(Range{lineRange});
          if (parts.size() != 1 || parts.front() != Any{"0", "1"})
            report_fatal_error("BLIF format");
          auto val = ConstantRef::fromBool(parts.front() == "1");
          auto [found, it] =
              names.findOrInsert(outputIdent, [&]() { return val; });
          if (found) {
            it.val().as<WireRef>().replaceAllUsesWith(val);
            it.val() = val;
          }
          continue;
        }

        while (tokIt != tok.end() && (*tokIt).front() == Any{'0', '1', '-'}) {
          line = getLine();
          auto lineRange = Tokenizer{line, " \t\n\\"};
          SmallVec<std::string_view, 2> parts(Range{lineRange});
          if (parts.size() < 2)
            report_fatal_error("BLIF format");

          auto inputs = parts[0];
          auto output = parts[1];

          if (inputs.size() != size_t(inputIdents.size()) ||
              output.size() != 1 || output != Any{"0", "1"})
            report_fatal_error("BLIF format");

          if (lut.getRawNumBits() == 0) {
            lut = PatBigInt::fromFourState(!(output == "1"),
                                           1ull << inputIdents.size());
          }

          UnsizedBitSet<StaticVec<uint32_t, 1>> set(inputs.size());
          StaticVec<uint32_t, 32> freeBits;
          for (auto [i, c] : Range{inputs}.reverse().enumerate()) {
            switch (c) {
            case '0':
              set[i] = 0;
              break;
            case '1':
              set[i] = 1;
              break;
            case '-':
              freeBits.push_back(i);
              break;
            }
          }

          uint32_t max = 1ull << freeBits.size();
          for (uint32_t i = 0; i < max; i++) {
            DynBitField bits(i, 0, freeBits.size());
            for (uint32_t j = 0; j < freeBits.size(); j++) {
              set[freeBits[j]] = !!bits.at(j);
            }

            lut.setBit(set.raw().front(), output == "1");
          }
        }

        assert(lut.getNumBits() != 0);

        LUTMutInstr lutInstr{
            ctx,
            names
                .findOrInsert(outputIdent,
                              [&]() { return ctx.getStore<Wire>().create(1); })
                .second.val()
                .as<WireRef>(),
            ctx.getStore<Constant>().findOrInsert(lut),
            inputIdents.transform([&](size_t, auto name) {
              return names
                  .findOrInsert(
                      name, [&]() { return ctx.getStore<Wire>().create(1); })
                  .second.val();
            })};
        build.buildLUT(std::move(lutInstr));
      }
    }

    DYNO_DBG_RUN({
      bool bad = false;
      for (auto [k, v] : names) {
        if (auto ref = v.dyn_as<ObjRef<Wire>>()) {
          auto wire = ctx.resolve(ref);
          if (wire.getNumDefs() == 0) {
            std::print(dbgs(), "zero def: \"{}\"\n", k);
            bad = true;
          } else if (wire.getNumDefs() > 1) {
            std::print(dbgs(), "multi def: \"{}\"\n", k);
            bad = true;
          }
        }
      }
      if (bad)
        report_fatal_error("bad blif file");
    })
  }
};

class ABCPass : public Pass<ABCPass> {
  Context &ctx;

#ifdef DYNO_USE_ABC
  static int runAbcInProcess(const std::string &cmd) {
    auto *pAbc = abc::Abc_FrameGetGlobalFrame();
    int status = abc::Cmd_CommandExecute(pAbc, cmd.c_str());
    abc::Abc_Stop();
    return status;
  }
#endif

  void runOnAIG(InstrRef aigInstr) {
    auto aigRef = aigInstr.def(0)->as<LogicGraphRef>();
    {
      std::ofstream blifFile{"aig.blif"};
      BLIF_Printer print{ctx, blifFile};
      print.print(aigRef);
    }

    auto cmd = std::regex_replace(
        config.abcCmd, std::regex("\\$\\{liberty-path\\}"), config.path);

#ifdef DYNO_USE_ABC
    if (int abcStatus = runAbcInProcess(cmd); abcStatus != 0)
      report_fatal_error(
          ("ABC command failed with status " + std::to_string(abcStatus))
              .c_str());
#else
    system(("yosys-abc -q \"" + cmd + "\"").c_str());
#endif

    MMap mappedFile{"mapped.blif"};
    BLIF_Parser parse{ctx, StringRef{mappedFile.data(), mappedFile.size()}};
    parse.parse(aigRef);
  }

  void runOnModule(ModuleIRef module) {
    for (auto instr : module.block()) {
      if (instr.isOpc(LOGIC_GRAPH_DEF))
        runOnAIG(instr);
    }
  }

public:
#define CONFIG_STRUCT_LAMBDA(FIELD, ENUM)                                      \
  FIELD(std::string, path, )                                                   \
  FIELD(std::string, abcCmd,                                                   \
        "read_blif aig.blif; read_lib -X "                                     \
        "sky130_fd_sc_hd__lpflow_inputiso1p_1 -X "                             \
        "sky130_fd_sc_hd__lpflow_isobufsrc_1 -X sky130_fd_sc_hd__clkinv_1 "    \
        "-w ${liberty-path}"                                                   \
        "; strash; &get -n; &fraig -x; "                                       \
        "&put; scorr; dc2; dretime; strash; &get -n; &dch -f; &nf; &put;"      \
        "print_stats; write_blif "                                             \
        "mapped.blif")
  CONFIG_STRUCT(CONFIG_STRUCT_LAMBDA)
#undef CONFIG_STRUCT_LAMBDA
  Config config;

  void runWrapper(auto &&runFunc) { runFunc(); }

  void run() {
    runWrapper([&] {
      for (auto mod : ctx.getCtx<HWDialectContext>().activeModules()) {
        runOnModule(mod.iref());
      }
    });
  }

  void runModule(ModuleRef mod) {
    runWrapper([&] { runOnModule(mod.iref()); });
  }
  void runAIG(LogicGraphRef graph) {
    runWrapper([&] { runOnAIG(graph->defUse.getSingleDef()->instr()); });
  }

  static constexpr auto runFuncs =
      mk_tuple(&ABCPass::runModule, &ABCPass::runAIG, &ABCPass::run);

  auto make(Context &ctx) { return ABCPass(ctx); }
  explicit ABCPass(Context &ctx) : ctx(ctx) {}
};
} // namespace dyno
