// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fconstexpr-steps=1000 -fcontract-evaluation-semantic=observe -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fconstexpr-steps=1000 -fcontract-evaluation-semantic=enforce -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fconstexpr-steps=1000 -fcontract-evaluation-semantic=observe -verify %s -fexperimental-new-constant-interpreter
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fconstexpr-steps=1000 -fcontract-evaluation-semantic=enforce -verify %s -fexperimental-new-constant-interpreter
// expected-no-diagnostics

// Predicates that stay within the step limit count against it like the rest
// of the evaluation, once each: a function with two such preconditions and a
// postcondition, called repeatedly in one constant expression, stays within
// the limit.

constexpr bool cheap() {
  int n = 0;
  for (int i = 0; i < 10; ++i)
    n += i;
  return n > 0;
}
constexpr int fine() pre(cheap()) pre(cheap()) post(r : r == 45) {
  int n = 0;
  for (int i = 0; i < 10; ++i)
    n += i;
  return n;
}
static_assert(fine() == 45);
static_assert(fine() + fine() == 90);
