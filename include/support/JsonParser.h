#pragma once

#include "support/Lexer.h"
#include "support/Result.h"
#include "support/StringRef.h"
#include "support/TemplateUtil.h"
#include "support/Tokenizer.h"
#include "support/TwoLevelSet.h"

#include <array>
#include <charconv>
#include <concepts>
#include <cstdint>
#include <memory>
#include <optional>
#include <ostream>
#include <print>
#include <sstream>
#include <string>
#include <string_view>
#include <type_traits>
#include <utility>

struct JsonTrueT {};
struct JsonFalseT {};
struct JsonNullT {};

constexpr JsonTrueT json_true;
constexpr JsonFalseT json_false;
constexpr JsonNullT json_null;

class Json {
  // clang-format off
#define FOR_KINDS(LAMBDA) \
  LAMBDA(String) LAMBDA(Integer) LAMBDA(Float) LAMBDA(Object) \
  LAMBDA(Array) LAMBDA(True) LAMBDA(False) LAMBDA(Null)
  // clang-format on
  enum Kind {
#define ENUM_FIELD(x) K_##x,
    FOR_KINDS(ENUM_FIELD)
#undef ENUM_FIELD
  };
public:
  using JsonString = StringRef;
  using JsonInteger = int64_t;
  using JsonFloat = double;
  using JsonObject = TwoLevelMap<StringRef, Json>;
  using JsonArray = Vec<Json, 16>;
  using JsonTrue = JsonTrueT;
  using JsonFalse = JsonFalseT;
  using JsonNull = JsonNullT;

private:
  Kind kind;
  union {
#define FIELD(nm) Json##nm f_##nm;
    FOR_KINDS(FIELD)
#undef FIELD
  };

public:
#define KIND_FUNCS(nm)                                                         \
  bool is##nm() const { return kind == K_##nm; }                               \
  auto &as##nm() { return f_##nm; }                                            \
  const auto &as##nm() const { return f_##nm; }                                \
  auto *dyn_as##nm() { return is##nm() ? &f_##nm : nullptr; }                  \
  const auto *dyn_as##nm() const { return is##nm() ? &f_##nm : nullptr; }      \
  Json(Json##nm &&val) : f_##nm(std::move(val)) { kind = K_##nm; }             \
  Json(const Json##nm &val) : f_##nm(val) { kind = K_##nm; }
  FOR_KINDS(KIND_FUNCS)
#undef KIND_FUNCS

public:
  Json(const Json &o) : kind(o.kind) {
    switch (kind) {
#define CASE(nm)                                                               \
  case K_##nm:                                                                 \
    std::construct_at(&f_##nm, o.as##nm());                                    \
    break;
      FOR_KINDS(CASE)
#undef CASE
    }
  }
  Json(Json &&o) : kind(o.kind) {
    switch (kind) {
#define CASE(nm)                                                               \
  case K_##nm:                                                                 \
    std::construct_at(&f_##nm, std::move(o.as##nm()));                         \
    break;
      FOR_KINDS(CASE)
#undef CASE
    }
  }

  ~Json() {
    switch (kind) {
#define CASE(nm)                                                               \
  case K_##nm:                                                                 \
    std::destroy_at(&f_##nm);                                                  \
    break;
      FOR_KINDS(CASE)
#undef CASE
    }
  }

  Json() : Json(json_null) {}

  Json &operator=(const Json &o) {
    std::destroy_at(this);
    std::construct_at(this, o);
    return *this;
  }
  Json &operator=(Json &&o) {
    std::destroy_at(this);
    std::construct_at(this, std::move(o));
    return *this;
  }
};

class JsonParser {
public:
  Lexer<false, false, true, false> lexer;

private:
  enum JsonOperators {
    _op_start = decltype(lexer)::TOK_OPS_START - 1,
    op_cbropen,
    op_cbrclose,
    op_abropen,
    op_abrclose,
    op_colon,
    op_comma,
    _op_end,
    _op_size = _op_end - _op_start - 1
  };
  constexpr static std::array<StringRef, _op_size> Operators = {"{", "}", "[",
                                                                "]", ":", ","};
  enum JsonKeywords {
    _kw_start = decltype(lexer)::TOK_OPS_START + (_op_size)-1,
    kw_true,
    kw_false,
    kw_null,
    _kw_end,
    _kw_size = _kw_end - _kw_start - 1
  };
  constexpr static std::array<StringRef, _kw_size> Keywords = {"true", "false",
                                                               "null"};

  template <typename Container, typename ParseItem, typename AddItem>
  Result<Json, ParseError> parseContainer(uint32_t close, ParseItem parseItem,
                                          AddItem addItem) {
    Container out;
    lexer.Pop();
    while (!lexer.peekIs(close)) {
      DYNO_EXPECT(item, parseItem());
      addItem(out, std::move(item));
      if (!lexer.popIf(op_comma))
        break;
    }
    DYNO_EXPECT(lexer.popExpect(close));
    return Json{std::move(out)};
  }

public:
  JsonParser(ArrayRef<char> data) : lexer(data, "", Operators, Keywords) {
    lexer.config.numericParseType =
        decltype(lexer)::Config::NumericParseType::RAW;
  }

  Result<Json, ParseError> parse() {
    switch (lexer.Peek().type) {
    case op_cbropen: {
      return parseContainer<Json::JsonObject>(
          op_cbrclose,
          [&]() -> Result<std::pair<StringRef, Json>, ParseError> {
            DYNO_EXPECT(key, lexer.popExpect(Token::STRING_LITERAL));
            DYNO_EXPECT(lexer.popExpect(op_colon));
            DYNO_EXPECT(value, parse());
            return std::pair{key.strLit.value, std::move(value)};
          },
          [](Json::JsonObject &out, std::pair<StringRef, Json> &&item) {
            out[item.first] = std::move(item.second);
          });
    }

    case op_abropen: {
      return parseContainer<Json::JsonArray>(
          op_abrclose, [&]() { return parse(); },
          [](Json::JsonArray &out, Json &&item) {
            out.emplace_back(std::move(item));
          });
    }

    case Token::NUMERIC_LITERAL: {
      auto token = lexer.Peek();
      auto text = token.numericLit.value;
      bool isFloat =
          Range{text}.any([](char c) { return c == Any{'.', 'e', 'E'}; });

      if (isFloat) {
        Json::JsonFloat value;
        auto [ptr, ec] = std::from_chars(text.begin(), text.end(), value);
        if (ec == std::errc{} && ptr == text.end()) {
          lexer.Pop();
          return value;
        }
      } else {
        Json::JsonInteger value;
        auto [ptr, ec] = std::from_chars(text.begin(), text.end(), value);
        if (ec == std::errc{} && ptr == text.end()) {
          lexer.Pop();
          return value;
        }
      }
      return lexer.makeErrorOnPeekToken("invalid numeric literal: {}", text);
    }
    case Token::STRING_LITERAL: {
      return lexer.Pop().strLit.value;
    }
    case kw_true: {
      lexer.Pop();
      return json_true;
    }
    case kw_false: {
      lexer.Pop();
      return json_false;
    }
    case kw_null: {
      lexer.Pop();
      return json_null;
    }
    default:
      return lexer.makeExpectedTokenError(
          lexer.Peek().type, op_cbropen, op_abropen, Token::NUMERIC_LITERAL,
          Token::STRING_LITERAL, kw_true, kw_false, kw_null);
    }
  }

  template <typename T> Result<T, Format> parseAs();
};

namespace json_detail {

template <auto Ptr> constexpr std::string_view get_name_impl() {
  std::string_view view{__PRETTY_FUNCTION__};
  Tokenizer tok{view, ".]"};
  std::string_view last;
  for (auto elem : tok)
    last = elem;
  return last;
}

template <std::size_t Idx, typename T>
constexpr decltype(auto) get_binding(T &obj) {
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wc++26-extensions"
  auto &[... p] = obj;
  auto &elem = p...[Idx];
  return elem;
#pragma clang diagnostic pop
}

template <typename T> struct IsOptional : std::false_type {};
template <typename T> struct IsOptional<std::optional<T>> : std::true_type {};

template <typename T> struct IsJsonArray : std::false_type {};
template <typename T, unsigned N>
struct IsJsonArray<SmallVec<T, N>> : std::true_type {};
template <typename T, uint32_t N>
struct IsJsonArray<Vec<T, N>> : std::true_type {};

template <typename T> struct IsKVArray : std::false_type {};
template <typename T, unsigned N>
struct IsKVArray<SmallVec<std::pair<StringRef, T>, N>> : std::true_type {};
template <typename T, uint32_t N>
struct IsKVArray<Vec<std::pair<StringRef, T>, N>> : std::true_type {};

inline Format wrongType(StringRef name, const char *expected) {
  if (name.empty())
    return Format{"expected JSON {}", expected};
  return Format{"field \"{}\" has wrong type, expected {}", name, expected};
}

template <typename T>
Result<T, Format> jsonObjectToStruct(Json::JsonObject &json, StringRef name);

template <typename T>
Result<T, Format> jsonToStruct(Json &json, StringRef name = "") {
  if constexpr (IsOptional<T>::value) {
    if (json.isNull())
      return T{};

    DYNO_EXPECT(value, jsonToStruct<typename T::value_type>(json, name));
    return T{std::move(value)};
  } else if constexpr (std::is_same_v<T, bool>) {
    if (json.isTrue())
      return true;
    if (json.isFalse())
      return false;
    return wrongType(name, "boolean");
  } else if constexpr (std::is_floating_point_v<T>) {
    if (json.isFloat())
      return static_cast<T>(json.asFloat());
    if (json.isInteger())
      return static_cast<T>(json.asInteger());
    return wrongType(name, "number");
  } else if constexpr (std::integral<T>) {
    if (!json.isInteger())
      return wrongType(name, "integer");

    auto value = json.asInteger();
    if (!std::in_range<T>(value))
      return Format{"field \"{}\" is out of range for integer type", name};

    return static_cast<T>(value);
  } else if constexpr (std::is_same_v<T, StringRef>) {
    if (!json.isString())
      return wrongType(name, "string");

    return json.asString();
  } else if constexpr (IsKVArray<T>::value) {
    if (!json.isObject())
      return wrongType(name, "object");
    T rv;
    rv.reserve(json.asObject().size());
    for (auto [k, v] : json.asObject()) {
      DYNO_EXPECT(value, jsonToStruct<typename T::value_type>(v));
      rv.emplace_back(k, std::move(value));
    }
    return rv;
  } else if constexpr (IsJsonArray<T>::value) {
    if (!json.isArray())
      return wrongType(name, "array");
    T rv;
    rv.reserve(json.asArray().size());
    for (auto &elem : json.asArray()) {
      DYNO_EXPECT(value, jsonToStruct<typename T::value_type>(elem));
      rv.emplace_back(std::move(value));
    }
    return rv;
  } else {
    if (!json.isObject())
      return wrongType(name, "object");
    return jsonObjectToStruct<T>(json.asObject(), name);
  }
}

template <typename T>
Result<T, Format> jsonObjectToStruct(Json::JsonObject &json, StringRef name) {
  T rv{};
  static T cexpr;
  std::optional<Format> err;
  auto readField = [&](auto &field,
                       StringRef fieldName) -> Result<void, Format> {
    using FieldT = std::remove_cvref_t<decltype(field)>;
    auto it = json.find(fieldName);
    if (it == json.end()) {
      if constexpr (IsOptional<FieldT>::value)
        return {};
      return Format{"missing required field \"{}\"", fieldName};
    }
    DYNO_EXPECT(value, jsonToStruct<FieldT>(it.val(), fieldName));
    field = std::move(value);
    return {};
  };
  constexpr_for<__builtin_structured_binding_size(T)>([&]<std::size_t I>() {
    if (err)
      return;
    auto &field = get_binding<I>(rv);
    auto res = readField(field, get_name_impl<&get_binding<I>(cexpr)>());
    if (!res)
      err = std::move(res.error());
  });
  if (err)
    return std::move(*err);
  return rv;
}

class JsonWriter {
  std::ostream &os;
  int indent;
  bool escape;

  Result<void, Format> writeString(StringRef value) {
    std::print(os, "\"");
    if (escape)
      StringHelpers::escape(os, value.data(), value.size());
    else
      std::print(os, "{}", value);
    std::print(os, "\"");
    return {};
  }

  void writeIndent(int depth) {
    if (indent)
      std::print(os, "{}", std::string(depth * indent, ' '));
  }

  void writeNewlineIndent(int depth) {
    if (indent) {
      std::print(os, "\n");
      writeIndent(depth);
    }
  }

  void writeColon() {
    std::print(os, ":");
    if (indent)
      std::print(os, " ");
  }

public:
  JsonWriter(std::ostream &os, int indent, bool escape)
      : os(os), indent(indent), escape(escape) {}

  template <typename T>
  Result<void, Format> writeValue(const T &value, int depth) {
    if constexpr (IsOptional<T>::value || std::is_pointer_v<T>) {
      if (!value) {
        std::print(os, "null");
        return {};
      }
      if constexpr (IsOptional<T>::value)
        return writeValue(*value, depth);
      using Pointee = std::remove_cv_t<std::remove_pointer_t<T>>;
      return writeValue<Pointee>(*value, depth);
    } else if constexpr (std::is_same_v<T, StringRef>) {
      return writeString(value);
    } else if constexpr (std::is_arithmetic_v<T>) {
      std::print(os, "{}", value);
      return {};
    } else if constexpr (IsKVArray<T>::value) {
      std::print(os, "{{");
      for (auto [front, k, v] : Range{value}.mark_front().flat()) {
        if (!front)
          std::print(os, ",");
        writeNewlineIndent(depth + 1);
        writeString(k);
        writeColon();
        DYNO_EXPECT(writeValue(v, depth + 1));
      }
      if (!value.empty())
        writeNewlineIndent(depth);
      std::print(os, "}}");
      return {};
    } else if constexpr (IsJsonArray<T>::value) {
      std::print(os, "[");
      for (auto [front, elem] : Range{value}.mark_front()) {
        if (!front)
          std::print(os, ",");
        writeNewlineIndent(depth + 1);
        DYNO_EXPECT(writeValue(elem, depth + 1));
      }
      if (!value.empty())
        writeNewlineIndent(depth);
      std::print(os, "]");
      return {};
    } else {
      return writeObject(value, depth);
    }
  }

  template <typename T>
  Result<void, Format> writeObject(const T &value, int depth) {
    std::print(os, "{{");

    auto writeEntry = [&](StringRef key,
                          const auto &val) -> Result<void, Format> {
      writeNewlineIndent(depth + 1);
      DYNO_EXPECT(writeString(key));
      writeColon();
      DYNO_EXPECT(writeValue(val, depth + 1));
      return {};
    };

    static T cexpr;
    std::optional<Format> err;
    constexpr size_t numFields = __builtin_structured_binding_size(T);
    constexpr_for<numFields>([&]<std::size_t I>() {
      if (err)
        return;

      const auto &field = get_binding<I>(value);
      using FieldT = std::remove_cvref_t<decltype(field)>;
      constexpr auto fieldName = get_name_impl<&get_binding<I>(cexpr)>();

      if constexpr (IsOptional<FieldT>::value)
        if (!field)
          return;

      if (I != 0)
        std::print(os, ",");
      auto res = writeEntry(fieldName, field);
      if (!res)
        err = std::move(res.error());
    });

    if (err)
      return std::move(*err);

    if (numFields != 0)
      writeNewlineIndent(depth);

    std::print(os, "}}");
    return {};
  }
};

} // namespace json_detail

template <typename T>
Result<std::string, Format> toJsonString(const T &value, int indent = 2,
                                         bool escape = true) {
  std::ostringstream os;
  DYNO_EXPECT(
      (json_detail::JsonWriter{os, indent, escape}.writeValue(value, 0)));
  return std::move(os).str();
}

template <typename T> Result<T, Format> parseJson(StringRef data) {
  return JsonParser{data}.parseAs<T>();
}

template <typename T> Result<T, Format> JsonParser::parseAs() {
  auto parsed = parse();
  if (!parsed)
    return Format{"{}", lexer.errorToString(std::move(parsed.error()))};

  DYNO_EXPECT(res, json_detail::jsonToStruct<T>(*parsed));
  return std::move(res);
}
