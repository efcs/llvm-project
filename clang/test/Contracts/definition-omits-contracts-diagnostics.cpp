// RUN: %clang_cc1 -std=c++26 -fcontracts -Wunused-parameter -fsyntax-only -verify %s

// A definition that omits the contracts of its function's first declaration
// has no copy of them, but is still subject to them: a parameter a
// postcondition odr-uses must be const on the definition too
// ([dcl.contract.func]), and the diagnostic names the definition's parameter,
// with the note on its type; and a parameter the contracts name is used,
// though the definition's body does not name it.

void named(const int x) post(x > 0); // expected-error {{parameter 'y' referenced in contract postcondition must be declared const}}
void named(int y) {}                 // expected-note {{parameter of type 'int' is declared here}}

void second(const int a, const int b) post(b > a); // expected-error {{parameter 'q' referenced in contract postcondition must be declared const}}
void second(const int p, int q) {}                 // expected-note {{parameter of type 'int' is declared here}}

struct S {
  void m(const int x) post(x > 0); // expected-error {{parameter 'y' referenced in contract postcondition must be declared const}}
};
void S::m(int y) {} // expected-note {{parameter of type 'int' is declared here}}

// No -Wunused-parameter for a parameter only the contracts use.
int used(int x, int w) pre(x > 0);
int used(int y, int z) { return z; }
int unused(int x, int w) pre(x > 0);
int unused(int y, int z) { return 0; } // expected-warning {{unused parameter 'z'}}
