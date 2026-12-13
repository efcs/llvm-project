// RUN: %clang_cc1 -std=c++98 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++03 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++98 -fsyntax-only -verify=off %s -DOFF

// With -fcontracts, pre and post introduce function contract specifiers in
// every C++ language mode, as contract_assert introduces an assertion
// statement (contract-assert-cxx98.cpp): the grammar needs nothing from
// C++11.  Before C++26 each is an
// extension.  A member function's may name its members and `this`.
// Without -fcontracts, pre and post are ordinary identifiers.

#ifndef OFF
int f(const int x) pre(x > 0) post(r : r > x); // expected-warning {{preconditions are a C++2c extension}} \
                                         // expected-warning {{postconditions are a C++2c extension}}

int g(const int x) post(r : r == x) { return x; } // expected-warning {{postconditions are a C++2c extension}}

struct S {
  int m;
  int get() const pre(m > 0) post(r : r == this->m) { return m; } // expected-warning {{preconditions are a C++2c extension}} \
                                                                  // expected-warning {{postconditions are a C++2c extension}}
  void set(int v) pre(v != m); // expected-warning {{preconditions are a C++2c extension}}
};

void S::set(int v) pre(v != m) { m = v; } // expected-warning {{preconditions are a C++2c extension}}
#else
int pre = 0, post = 1;
int h(int x) { return x + pre + post; }
// off-no-diagnostics
#endif
