// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s

// A lambda that implicitly captures `this` only for a contract assertion is
// ill-formed (P2900 [expr.prim.lambda.closure]).  A `this` in an unevaluated
// operand outside the assertion -- sizeof, decltype, noexcept, a
// non-polymorphic typeid -- is not an odr-use and captures nothing, so it
// does not make the capture valid.  An
// evaluated use does.

namespace std { class type_info; }

struct A {
  int x;
  void h() {
    [&] { // expected-error {{'this' is used only in contract assertions and must be captured explicitly}}
      (void)sizeof(this);
      contract_assert(x > 0);
    }();
    [&] { // expected-error {{'this' is used only in contract assertions and must be captured explicitly}}
      decltype(this) p = nullptr;
      (void)noexcept(this);
      (void)p;
      contract_assert(x > 0);
    }();
    [&] { // expected-error {{'this' is used only in contract assertions and must be captured explicitly}}
      (void)typeid(this);
      contract_assert(x > 0);
    }();
    [&] {
      (void)this;
      contract_assert(x > 0);
    }();
  }
};
