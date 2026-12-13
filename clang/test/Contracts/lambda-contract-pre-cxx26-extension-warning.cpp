// RUN: %clang_cc1 -std=c++23 -fcontracts -fsyntax-only -verify=ext %s
// RUN: %clang_cc1 -std=c++17 -fcontracts -fsyntax-only -verify=ext %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify=none %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wpre-c++26-compat -fsyntax-only -verify=compat %s

// A lambda's contract specifiers, parsed where they are written, draw the
// same -Wc++26-extensions warning before C++26 as a function's, once each
// (the function case is
// contracts-pre-cxx26-extension-warning.cpp).

// none-no-diagnostics

auto l = [](int x) -> int pre(x > 0) post(r : r > 0) { contract_assert(x > 0); return x; };
// ext-warning@-1 {{preconditions are a C++2c extension}}
// ext-warning@-2 {{postconditions are a C++2c extension}}
// ext-warning@-3 {{assertion statements are a C++2c extension}}
// compat-warning@-4 {{preconditions are incompatible with C++ standards before C++2c}}
// compat-warning@-5 {{postconditions are incompatible with C++ standards before C++2c}}
// compat-warning@-6 {{assertion statements are incompatible with C++ standards before C++2c}}

auto r = [](const int x) __pre(x > 0) { __contract_assert(x > 0); return x; };
