// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A contract assertion's own attributes are checked against a statement that
// holds its predicate, not against a stand-in with no storage for its
// children, which would be read past its end.  [[clang::nomerge]] looks
// for calls in the statement: it applies to
// an assertion whose predicate calls a function and is ignored, with the usual
// warning, on one whose predicate does not.

bool check(int);
void f(int x) { contract_assert [[clang::nomerge]] (check(x)); }
void g(int x) { contract_assert [[clang::nomerge]] (x > 0); } // expected-warning {{'clang::nomerge' attribute is ignored because there exists no call expression inside the statement}}
int h(int x) pre [[clang::nomerge]] (check(x)) post [[clang::nomerge]] (r : check(r));
