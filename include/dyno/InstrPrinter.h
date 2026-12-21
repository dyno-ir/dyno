#pragma once

#include "DialectInfo.h"
#include "dyno/CFG.h"
#include "dyno/Constant.h"
#include "dyno/DebugInfo.h"
#include "dyno/DialectInfo.h"
#include "dyno/IDs.h"
#include "dyno/Obj.h"
#include "dyno/Symbol.h"
#include "hw/HWContext.h"
#include "support/Bits.h"
#include "support/CallableRef.h"
#include "support/DenseMap.h"
#include "support/RTTI.h"
#include "support/TempBind.h"
#include "support/Tuple.h"
#include "support/TwoLevelSet.h"
#include "support/Utility.h"
#include <array>
#include <bit>
#include <cstring>
#include <dyno/Instr.h>
#include <dyno/Interface.h>
#include <initializer_list>
#include <iostream>
#include <limits>
#include <ostream>

namespace dyno {

struct OStreamWrapper {
  std::ostream *os = nullptr;

  template <typename T> OStreamWrapper &operator<<(const T &t) {
    *os << t;
    return *this;
  }

  operator std::ostream &() { return *os; }
  OStreamWrapper() = default;
  OStreamWrapper(std::ostream &os) : os(&os) {};
};

class IndentPrinter {
public:
  OStreamWrapper str;

  int indent = 0;

  void addIndent() { indent++; }
  void removeIndent() { indent--; }
  void printIndent() {
    for (int i = 0; i < indent; i++)
      str << "  ";
  }
  void printNewLineIndent() {
    str << '\n';
    for (int i = 0; i < indent; i++)
      str << "  ";
  }

  IndentPrinter(OStreamWrapper str) : str(str) {}
  IndentPrinter() : str() {}
};

struct IntroducedName {
  enum Type : uint8_t { NUMERIC, STRING };
  // use pointer msbit / 7th bit of last prefix char
  auto type() { return BitField<uint8_t, 1, 7>(storage.raw.back()); }
  auto type() const {
    return BitField<const uint8_t, 1, 7>(storage.raw.back());
  }

  std::string str() const {
    switch (type()) {
    case NUMERIC: {
      // type bit is zero so nothing to do
      auto len = strnlen(this->storage.numeric.prefix.data(), 4);
      auto str = StringRef{this->storage.numeric.prefix.data(), len};
      auto rv = std::format("{}{}", str, this->storage.numeric.num);
      return rv;
    }
    case STRING:
      // set pointer msbit back to zero
      uintptr_t val = reinterpret_cast<uintptr_t>(this->storage.string) &
                      ~bit_mask_msb<uintptr_t>();
      return reinterpret_cast<const char *>(val);
    }
    dyno_unreachable("unknown type");
  }

  IntroducedName() = default;

  IntroducedName(uint32_t numeric, std::array<char, 4> prefix)
      : storage{.numeric = {numeric, {prefix}}} {
    type() = NUMERIC;
  }
  IntroducedName(uint32_t numeric)
      : storage{.numeric = {numeric, {'\0', '\0', '\0', '\0'}}} {
    type() = NUMERIC;
  }
  // non-owned string
  IntroducedName(const char *string) : storage{.string = string} {
    type() = STRING;
  }

  auto &asNumeric() {
    assert(type() == NUMERIC);
    return storage.numeric;
  }
  auto &asString() {
    assert(type() == STRING);
    return storage.string;
  }

protected:
  union {
    struct {
      uint32_t num;
      std::array<char, 4> prefix;
    } numeric;
    const char *string;
    std::array<uint8_t, 8> raw;
  } storage;
};

class PrinterBase {
public:
private:
  DenseMap<DynObjRef, IntroducedName> introduced;
  uint32_t numericNameCnt = 0;

  UnsizedBitSet<SmallVec<uint64_t, 2>> usingDialectMap = (MAX_NUM_DIALECTS);
  SmallVec<DialectID, 4> usingDialects;
  DenseSet<uint32_t> shadowedOpcs;
  DenseSet<uint16_t> shadowedTys;

  template <typename Info, typename Key, typename MakeKey>
  void shadowNames(Interface<Info> infoI, DenseSet<Key> &shadowed,
                   MakeKey makeKey) {
    shadowed.clear();
    TwoLevelMap<StringRef, Key> owners;
    for (auto dialect : usingDialects) {
      for (auto [i, info] : Range{infoI[dialect]}.enumerate()) {
        if (info.name.empty())
          continue;
        Key key = makeKey(dialect, i);
        auto [found, it] =
            owners.findOrInsert(StringRef{info.name}, [&] { return key; });
        if (!found)
          continue;
        shadowed.insert(it.val());
        it.val() = key;
      }
    }
  }

  bool needsQualifier(DialectType type) {
    return !usingDialectMap[type.getDialectID()] ||
           shadowedTys.contains(type.rawMasked());
  }
  bool needsQualifier(DialectOpcode opc) {
    return !usingDialectMap[opc.getDialectID()] ||
           shadowedOpcs.contains(opc.raw());
  }

protected:
  TempBindPtr<SourceLocInfo<Instr>>
      sourceLocInfo; // todo: remove, lookup via ctx

public:
  IndentPrinter indentPrint;
  Interface<DialectInfo> dialectI;
  Interface<TyInfo> tyI;
  Interface<OpcodeInfo> opcodeI;
  // may be unset, printers must be able to handle both.
  // can print with more fidelity when set though.
  Context *ctx = nullptr;
  CallableRef<void(InstrRef)> instrPrefixHook{};

public:
  struct type {
    using print_fn = CallableRef<bool(FatDynObjRef<>, bool)>;
  };
  struct opc {
    using print_fn = CallableRef<bool(FatDynObjRef<>, bool)>;
  };
  using name_fn = CallableRef<std::optional<IntroducedName>(FatDynObjRef<>)>;
  Interfaces<NUM_DIALECTS, type::print_fn, opc::print_fn, name_fn> interfaces;

  OStreamWrapper str;

  PrinterBase(OStreamWrapper str, Interface<DialectInfo> dialectI,
              Interface<TyInfo> tyI, Interface<OpcodeInfo> opcodeI)
      : indentPrint(str), dialectI(dialectI), tyI(tyI), opcodeI(opcodeI),
        str(str) {}
  PrinterBase(Interface<DialectInfo> dialectI, Interface<TyInfo> tyI,
              Interface<OpcodeInfo> opcodeI)
      : indentPrint(), dialectI(dialectI), tyI(tyI), opcodeI(opcodeI), str() {}

  void printDialectDot(DialectType type) {
    if (needsQualifier(type))
      str << dialectI[type.getDialectID()]->name << '.';
  }
  void printDialectDot(DialectOpcode opc) {
    if (needsQualifier(opc))
      str << dialectI[opc.getDialectID()]->name << '.';
  }

  void printType(DialectType type) {
    printDialectDot(type);
    str << tyI[type].name;
  }
  void printType(DynObjRef ref) { printType(ref.getType()); }

  void printOpcode(DialectOpcode opc) {
    printDialectDot(opc);
    str << opcodeI[opc.getDialectID()][opc.getOpcodeID()].name;
  }
  void printOpcode(InstrRef ref) { printOpcode(ref.getDialectOpcode()); }

  void addUsing(DialectID dialect) {
    if (auto it = Range{usingDialects}.find(dialect); it != usingDialects.end())
      usingDialects.erase(it);
    usingDialects.push_back(dialect);
    usingDialectMap[dialect] = 1;
    shadowNames(opcodeI, shadowedOpcs, [](DialectID dialect, size_t idx) {
      return DialectOpcode{dialect.num, OpcodeID::num_t(idx)}.raw();
    });
    shadowNames(tyI, shadowedTys, [](DialectID dialect, size_t idx) {
      return DialectType{dialect.num, TyID::num_t(idx)}.raw();
    });
  }

  ArrayRef<DialectID> getUsings() { return usingDialects; }

  void printUsings() {
    for (auto dialect : usingDialects)
      str << "using " << dialectI[dialect]->name << '\n';
  }

  void printDefOrUse(FatDynObjRef<> ref, bool didIntroduce) {
    if (auto func = interfaces.getVal<type::print_fn>(ref.getDialectID())) {
      if (func(ref, didIntroduce))
        return;
    }
    printType(ref);
  }

  void printCustom(FatDynObjRef<> ref) {
    if (!ref.isCustom())
      return;
    str << '(' << ref.getCustom() << ')';
  }

  bool isIntroduced(DynObjRef ref) { return introduced.contains(ref); }

  std::pair<bool, IntroducedName &> introduceNameFor(FatDynObjRef<> ref) {
    DynObjRef noCustom = ref;
    noCustom.clearCustom();
    auto [found, it] = introduced.findOrInsert(noCustom, [&] -> IntroducedName {
      if (auto func = interfaces.getVal<name_fn>(ref.getDialectID())) {
        if (auto nm = func(ref))
          return *nm;
      }
      return IntroducedName{numericNameCnt++};
    });
    return {found, it.val()};
  }

  void printRefOrUse(FatDynObjRef<> ref, bool forceIntroduce = false) {
    if (ref.getObjID() == ObjID::invalid() && !ref.getCustom()) {
      str << "nullref";
      return;
    }

    if (tyI[ref].printIntroduceUses() || forceIntroduce) {
      auto [found, name] = introduceNameFor(ref);
      str << '%' << name.str();
      if (!found) {
        str << (tyI[ref].printDefUseAgnostic() ? ":" : ":?");
        printDefOrUse(ref, true);
      }
      return;
    }

    DynObjRef noCustom = ref;
    noCustom.clearCustom();
    auto it = introduced.find(noCustom);
    if (it) {
      str << '%' << it.val().str();
    } else {
      printDefOrUse(ref, false);
    }
  }

  bool introduce(FatDynObjRef<> ref) {
    auto [found, name] = introduceNameFor(ref);
    str << '%' << name.str() << ":";
    return found;
  }

  void introduceAndPrintDef(FatDynObjRef<> ref) {
    bool found = false;
    if (1 || !Operand::isDefUseOperand(ref) ||
        ref.as<FatDynObjRef<InstrDefUse>>()->getNumUses() != 0) {
      found = introduce(ref);
    } else {
      str << ":";
    }
    if (!found)
      printDefOrUse(ref, true);
  }

  void reset() {
    introduced.clear();
    numericNameCnt = 0;
  }

  void printBlock(BlockRef block) {
    if (block.empty()) {
      str << "{}";
      return;
    }
    str << "{\n";
    indentPrint.addIndent();
    for (auto it : block) {
      indentPrint.printIndent();
      printInstr(it);
    }
    indentPrint.removeIndent();
    if (!block.empty())
      indentPrint.printIndent();
    str << "}";
  }

  void tryPrintSrcLoc(ObjRef<Instr> instr) {
    if (!sourceLocInfo)
      return;
    bool any = false;
    for (auto [i, loc] :
         Range{sourceLocInfo->getSourceLocs(instr)}.enumerate()) {
      any = true;
      if (i == 0)
        str << "  [";
      else
        str << ", ";
      if (loc.beginLine == loc.endLine) {
        std::print(str, "\"{}:{}:{}-{}\"", loc.fileName, loc.beginLine,
                   loc.beginCol, loc.endCol);
      } else {
        std::print(str, "\"{}:{}.{}-{}.{}\"", loc.fileName, loc.beginLine,
                   loc.beginCol, loc.endLine, loc.endCol);
      }
    }
    if (any)
      str << "]";
  }

  void printInstr(InstrRef instr, bool trailingNewline = true,
                  bool expandBlocks = true) {
    if (instrPrefixHook)
      instrPrefixHook(instr);
    printOpcode(instr);
    str << ' ';

    for (size_t i = 0; i < instr.getNumOperands(); i++) {
      auto ref = instr.operand(i)->fat();
      if (i < instr.getNumDefs()) {
        introduceAndPrintDef(ref);
      } else {
        printRefOrUse(ref);
      }

      if (i != instr.getNumOperands() - 1)
        str << ", ";
    }

    bool first = 1;
    for (size_t i = 0; i < instr.getNumDefs(); i++) {
      if (auto asBlock = instr.def(i)->dyn_as<BlockRef>()) {
        if (first) {
          first = 0;
          str << ' ';
        }
        if (expandBlocks)
          printBlock(asBlock);
      }
    }

    tryPrintSrcLoc(instr);

    if (trailingNewline)
      str << '\n';
  }

  void toStream(std::ostream &os, InstrRef instr) {
    auto backup = str;
    indentPrint.str = os;
    str = os;
    printInstr(instr, false);
    indentPrint.str = backup;
    str = backup;
  }
  void toStream(std::ostream &os, DialectOpcode opc) {
    auto backup = str;
    indentPrint.str = os;
    str = os;
    printOpcode(opc);
    indentPrint.str = backup;
    str = backup;
  }
  std::string toString(InstrRef instr) {
    std::stringstream stringstr;
    toStream(stringstr, instr);
    return std::move(stringstr).str();
  }
  std::string toString(DialectOpcode opc) {
    std::stringstream stringstr;
    toStream(stringstr, opc);
    return std::move(stringstr).str();
  }
};

class Printer : public PrinterBase {
protected:
  using PrinterBase::opc;
  using PrinterBase::type;

public:
  Printer(OStreamWrapper str, Interface<DialectInfo> dialectI,
          Interface<TyInfo> tyI, Interface<OpcodeInfo> opcodeI)
      : PrinterBase(str, dialectI, tyI, opcodeI) {}
};

// with context, uses context's info (including dynamic)
template <typename... Printers>
class ContextPrinterWrapper : public PrinterBase {

protected:
  Tuple<Printers...> printers;

public:
  ContextPrinterWrapper(Context &ctx, OStreamWrapper str)
      : PrinterBase(
            str,
            Interface<DialectInfo>{ctx.getDialectInfos().dialectInfoArr.data()},
            Interface<TyInfo>{ctx.getDialectInfos().typeInfoArr.data()},
            Interface<OpcodeInfo>{ctx.getDialectInfos().opcodeInfoArr.data()}),
        printers{(static_cast<void>(sizeof(Printers)), this)...} {
    this->ctx = &ctx;
  }

  ContextPrinterWrapper(Context &ctx)
      : PrinterBase(
            Interface<DialectInfo>{ctx.getDialectInfos().dialectInfoArr.data()},
            Interface<TyInfo>{ctx.getDialectInfos().typeInfoArr.data()},
            Interface<OpcodeInfo>{ctx.getDialectInfos().opcodeInfoArr.data()}),
        printers{(static_cast<void>(sizeof(Printers)), this)...} {
    this->ctx = &ctx;
  }
};

// context-less, carries own info
template <typename... Printers>
class PrinterWrapper : private AutoDialectInfos<Printers::dialect...>,
                       public PrinterBase {

protected:
  Tuple<Printers...> printers;

public:
  PrinterWrapper(OStreamWrapper str)
      : PrinterBase(str,
                    Interface<DialectInfo>{this->infos.dialectInfoArr.data()},
                    Interface<TyInfo>{this->infos.typeInfoArr.data()},
                    Interface<OpcodeInfo>{this->infos.opcodeInfoArr.data()}),
        printers{(static_cast<void>(sizeof(Printers)), this)...} {}
};

class CoreDialectPrinter {
  PrinterBase &base;

public:
  constexpr static DialectID dialect{DIALECT_CORE};

  CoreDialectPrinter(PrinterBase *base) : base(*base) {
    base->interfaces.registerVal<PrinterBase::type::print_fn>(
        DIALECT_CORE,
        CallableRef{this, &BindMethod<&CoreDialectPrinter::printTypeCore>::fv});
    base->interfaces.registerVal<PrinterBase::name_fn>(
        DIALECT_CORE,
        CallableRef{this, &BindMethod<&CoreDialectPrinter::getNameCore>::fv});
  }

  std::optional<IntroducedName> getNameCore(FatDynObjRef<> ref) {
    switch (ref.getTyID()) {
    case CORE_SYMBOL.type: {
      return IntroducedName{ref.as<SymbolRef>()->name.c_str()};
    }
    case CORE_BLOCK.type: {
      return IntroducedName{ref.getObjID(), std::to_array("b\0\0")};
    }
    default:
      return std::nullopt;
    }
  }

  bool printTypeCore(FatDynObjRef<> ref, bool didIntroduce) {
    switch (ref.getTyID()) {
    case CORE_CONSTANT.type: {
      base.str << '#' << ref.as<ConstantRef>();
      return true;
    }
    case CORE_SYMBOL.type: {
      auto asSymb = ref.as<SymbolRef>();
      base.printType(CORE_SYMBOL);
      if (!didIntroduce || asSymb->type) {
        std::print(base.str, "(\"{}\"", asSymb->name);
        if (asSymb->type) {
          std::print(base.str, ", ");
          base.printType(*asSymb->type);
        }
        std::print(base.str, ")");
      }
      return true;
    }
    default:
      return false;
    }
  }
};

} // namespace dyno
