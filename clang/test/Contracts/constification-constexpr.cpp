// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify=expected %s -fcontracts

// A postcondition evaluated during constant evaluation (constification.cpp).

constexpr int f(int x) post(r : r != 0) { // expected-error {{contract failed}}
  return x;
}

constexpr int do_test() {
  f(1); // OK
  f(0); // expected-note {{in call to 'f(0)'}}
  return 42;
}

constexpr int anchor = do_test(); // expected-error {{must be initialized}}
// expected-note@-1 {{in call to 'do_test()'}}
