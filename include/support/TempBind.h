#pragma once

#include <memory>
#include <optional>
#include <utility>

template <typename T> class [[nodiscard]] RAIIToken {
  T *parent;

public:
  RAIIToken(const RAIIToken &) = delete;
  RAIIToken &operator=(const RAIIToken &) = delete;
  RAIIToken(RAIIToken &&other) { this->RAIIToken::operator=(std::move(other)); }
  RAIIToken &operator=(RAIIToken &&other) {
    this->parent = other.parent;
    other.parent = nullptr;
    return *this;
  };
  RAIIToken(T &parent) : parent(&parent) {}
  ~RAIIToken() {
    if (parent)
      parent->unbind();
  }
};

template <typename T> class TempBind {
  T &assigned;

public:
  TempBind(T &assigned, const T &value) { assigned = value; }
  ~TempBind() { assigned = T(); }
};

template <typename T> class TempBindPtr {
  T *val = nullptr;

public:
  [[nodiscard]] RAIIToken<TempBindPtr> bind(T *toVal) {
    val = toVal;
    return RAIIToken<TempBindPtr>{*this};
  }
  void set(T *toVal) { val = toVal; }
  void unbind() { val = nullptr; }
  T *operator->() { return val; }
  T &operator*() { return *val; }
  auto operator=(T *val) {
    this->val = val;
    return *this;
  }
  explicit operator bool() const { return !!val; }
};

template <typename T, typename Container> class TempBindPtrStack {
  Container stack;

public:
  [[nodiscard]] RAIIToken<TempBindPtrStack> bind(T *toVal) {
    stack.push_back(toVal);
    return RAIIToken<TempBindPtrStack>{*this};
  }
  void unbind() { stack.pop_back(); }
  T *get() const { return stack.empty() ? nullptr : stack.back(); }
  T *operator->() const { return get(); }
  T &operator*() const { return *get(); }
  explicit operator bool() const { return !stack.empty(); }
};

// unsafe memory aquisition without init wrapper
template <typename T> class TempBindVal {
  union {
    T val;
  };

public:
  template <typename... Args> void emplace_unsafe(Args &&...args) {
    std::construct_at(&val, std::forward<Args>(args)...);
  }
  template <typename... Args>
  [[nodiscard]] RAIIToken<TempBindVal> emplace(Args &&...args) {
    emplace_unsafe(std::forward<Args>(args)...);
    return RAIIToken<TempBindVal>{*this};
  }
  void unbind() { std::destroy_at(&val); }
  T *operator->() { return &val; }
  T &operator*() { return val; }
  const T *operator->() const { return &val; }
  const T &operator*() const { return val; }

  TempBindVal() {};
  ~TempBindVal() {};
};

template <typename T, auto InitFunc> class Init : public T {
public:
  using T::T;
  constexpr Init(const T &t) : T(t) {}
  constexpr Init(T &&t) : T(std::move(t)) {}
  constexpr Init() : T(InitFunc()) {}
};

template <typename T> class Defer {
  std::optional<T> func;

public:
  Defer(T &&func) : func(std::forward<decltype(func)>(func)) {}
  void clear() { func.reset(); }
  ~Defer() {
    if (!func)
      return;
    func.value()();
  }
};
