// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s

// An entity potentially referenced in a potentially-evaluated expression is
// implicitly captured by every intervening lambda with a capture-default,
// odr-use or not ([expr.prim.lambda.capture]).  So a constant that a lambda
// with a capture-default names only in a contract assertion is captured
// only for the contract assertion, which P2900 [expr.prim.lambda.closure]
// makes ill-formed, although Clang forms no capture for a constant it
// does not odr-use.
// Named outside the contract assertions too, it is fine.  Without a
// capture-default nothing is captured and the program is valid
// (lambda-contract-only-capture-constant.cpp).

void f() {
  const int n = 5;
  constexpr int c = 6;
  auto l1 = [=] { contract_assert(n > 0); }; // expected-error {{local entity 'n' is used only in contract assertions and must be captured explicitly}}
  auto l2 = [&] { contract_assert(n > 0); }; // expected-error {{local entity 'n' is used only in contract assertions and must be captured explicitly}}
  auto l3 = [=] { contract_assert(c > 0); }; // expected-error {{local entity 'c' is used only in contract assertions and must be captured explicitly}}
  auto l4 = [=] pre(n > 0) {};               // expected-error {{local entity 'n' is used only in contract assertions and must be captured explicitly}}
  auto l5 = [=] { int k = n; contract_assert(n > 0); return k; };
  auto l6 = [=] { contract_assert(n > 0); return n; };
  auto l7 = [&, n] { contract_assert(n > 0); };
  auto l8 = [=] { (void)sizeof(n); contract_assert(c > 0); }; // expected-error {{local entity 'c' is used only in contract assertions and must be captured explicitly}}
  l1(); l2(); l3(); l4(); l5(); l6(); l7(); l8();
}

template <class T>
void g() {
  const int n = 5;
  auto l1 = [=] { contract_assert(n > 0); }; // expected-error {{local entity 'n' is used only in contract assertions and must be captured explicitly}}
  auto l2 = [=] pre(n > 0) {};               // expected-error {{local entity 'n' is used only in contract assertions and must be captured explicitly}}
  l1(); l2();
}
template void g<int>();
