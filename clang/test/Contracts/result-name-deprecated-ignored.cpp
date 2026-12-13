// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// [dcl.attr.deprecated] lists the entities the attribute may apply to, and a
// result name is not among them (it is not a variable), so [[deprecated]] on
// one is ignored with a warning, and the predicate's use of it does not
// warn.

int g(int x) post(r [[deprecated]] : r > 0) { return x; } // expected-warning {{'deprecated' attribute ignored}}
int h(int x) post(r [[deprecated("why")]] : r > 0) { return x; } // expected-warning {{'deprecated' attribute ignored}}
