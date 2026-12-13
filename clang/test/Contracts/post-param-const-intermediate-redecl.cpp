// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s

// A parameter odr-used in a postcondition must be const on every declaration
// of the function ([dcl.contract.func]), including those that do not repeat
// the postcondition -- however many redeclarations come between them and the
// one that introduced it, including one that follows an intermediate
// redeclaration that keeps the const.

int f(const int v) post(v > 0);
int f(const int m);
int f(int w); // expected-error {{parameter 'w' referenced in contract postcondition must be declared const}}

int g(const int v) post(v > 0);
int g(const int);
int g(const int u);
int g(int); // expected-error {{parameter 'v' referenced in contract postcondition must be declared const}}
