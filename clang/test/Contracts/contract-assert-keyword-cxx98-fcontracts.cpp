// RUN: %clang_cc1 -std=c++98 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++03 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++17 -fcontracts -fsyntax-only -verify %s

// With -fcontracts, contract_assert is a keyword in every C++ language mode
// (not only C++26), so it cannot name a
// variable, and it introduces an assertion statement, which before C++26 is
// an extension.  The C++26 half is contract-assert-keyword-cxx26-no-contracts.cpp.

int contract_assert = 1; // expected-error {{expected unqualified-id}}

void f(int x) {
  contract_assert(x > 0); // expected-warning {{assertion statements are a C++2c extension}}
}
