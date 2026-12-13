// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// The constant-evaluated shapes of result-name-copy-capture-deduced.cpp and
// result-name-copy-capture-deduced-template.cpp: a lambda in the
// postcondition of a function (template) with a deduced return type that
// captures the result name by copy captures it with the deduced type, and
// the postcondition is evaluated.

// The capture is of the deduced type.
constexpr auto c() post(r : [r] {
  static_assert(__is_same(decltype(r), int));
  return r == 2;
}()) {
  return 2;
}
static_assert(c() == 2);

namespace templates {
// The capture is of the deduced type, and the postcondition is evaluated.
template <class T>
constexpr auto c(T t) post(r : [r] {
  static_assert(__is_same(decltype(r), T));
  return r == 2;
}()) {
  return t;
}
static_assert(c(2) == 2);
static_assert(c(2L) == 2);

// A nested lambda, and a capture beside it.
template <class T>
constexpr auto n(const T t)
    post(r : [r, t] { return [r] { return r; }() == t; }()) {
  return t;
}
static_assert(n(5) == 5);
} // namespace templates
