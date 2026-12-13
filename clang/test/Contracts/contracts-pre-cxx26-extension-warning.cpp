// RUN: %clang_cc1 -std=c++23 -fcontracts -fsyntax-only -verify=ext %s
// RUN: %clang_cc1 -std=c++17 -fcontracts -fsyntax-only -verify=ext %s
// RUN: %clang_cc1 -std=c++11 -fcontracts -fsyntax-only -verify=ext %s
// RUN: %clang_cc1 -std=c++23 -fcontracts -Wno-c++26-extensions -fsyntax-only -verify=none %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify=none %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wpre-c++26-compat -fsyntax-only -verify=compat %s
// RUN: %clang -std=c++23 -fcontracts -fsyntax-only -Xclang -verify=ext %s

// Contracts are a C++26 feature, so with -fcontracts before C++26 each
// contract assertion written with a standard spelling draws a
// -Wc++26-extensions warning, once, wherever it is parsed -- late at the
// end of a class, or
// replayed after a function's declaration (a lambda's, parsed where it is
// written, is lambda-contract-pre-cxx26-extension-warning.cpp).  In C++26 it is a
// -Wpre-c++26-compat warning, off by default, as for Clang's other C++26
// features.  The reserved spellings __pre, __post and __contract_assert are
// this implementation's own and draw nothing.

// none-no-diagnostics

void f(const int x) pre(x > 0) post(x > 0);
// ext-warning@-1 {{preconditions are a C++2c extension}}
// ext-warning@-2 {{postconditions are a C++2c extension}}
// compat-warning@-3 {{preconditions are incompatible with C++ standards before C++2c}}
// compat-warning@-4 {{postconditions are incompatible with C++ standards before C++2c}}

void g(int x) { contract_assert(x > 0); }
// ext-warning@-1 {{assertion statements are a C++2c extension}}
// compat-warning@-2 {{assertion statements are incompatible with C++ standards before C++2c}}

int h(int x) post(r : r > 0) { return x; }
// ext-warning@-1 {{postconditions are a C++2c extension}}
// compat-warning@-2 {{postconditions are incompatible with C++ standards before C++2c}}

struct S {
  void m(int x) pre(x > 0);
  // ext-warning@-1 {{preconditions are a C++2c extension}}
  // compat-warning@-2 {{preconditions are incompatible with C++ standards before C++2c}}
  void n(int x) pre(x > 0) {}
  // ext-warning@-1 {{preconditions are a C++2c extension}}
  // compat-warning@-2 {{preconditions are incompatible with C++ standards before C++2c}}
};

template <class T> void t(T x) pre(x > 0) { contract_assert(x > 0); }
// ext-warning@-1 {{preconditions are a C++2c extension}}
// ext-warning@-2 {{assertion statements are a C++2c extension}}
// compat-warning@-3 {{preconditions are incompatible with C++ standards before C++2c}}
// compat-warning@-4 {{assertion statements are incompatible with C++ standards before C++2c}}

// The reserved spellings.
void r(const int x) __pre(x > 0) __post(x > 0) { __contract_assert(x > 0); }
