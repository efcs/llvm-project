// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// The constant-evaluated case of result-name-lambda-enclosing-scope.cpp: with
// a namespace-scope variable of the same name in view, the name after a
// lambda whose postcondition names a result name must still be the local
// one, not the namespace-scope one.



// With a namespace-scope variable of the same name in view, the name after
// the lambda must still be the local one, not the namespace-scope one.
constexpr int r = 100;
constexpr int q5() {
  int r = 5;
  auto l = [](int y) post(r : r > 0) { return y; };
  return r + l(1);
}
static_assert(q5() == 6);
