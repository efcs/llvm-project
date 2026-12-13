// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// Redeclarations of a function first declared through a function type alias
// (the declaration alone is checked by
// contract-on-function-type-alias-declaration.cpp).  The first declaration
// owns the specifiers and names no parameter; a later declaration may repeat
// them naming the parameters, the definition may omit them, and specifiers
// that differ are diagnosed as for any redeclaration.

using ft = int(int);

ft f post(r : r != 0);
int f(int x) post(r : r != 0);
int f(int x) { return x ? x : 1; }

struct S {
  ft m pre(true) post(r : r > 0);
};
int S::m(int y) { return y + 1; }

ft d post(r : r != 0); // expected-note {{contract previously specified with a non-equivalent condition}}
int d(int x) post(r : r == 0); // expected-error {{function redeclaration differs in contract specifier sequence}} expected-note {{contract specified here}}

// A function first declared without contracts cannot gain them through an
// alias-declared redeclaration.
int e(int); // expected-note {{previously declared without contracts here}}
ft e pre(true); // expected-error {{function redeclaration differs in contract specifier sequence}}
