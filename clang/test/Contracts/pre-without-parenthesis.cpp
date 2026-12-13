// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A precondition or postcondition whose predicate is not parenthesized is
// diagnosed once, and parsing recovers: on a namespace-scope declaration
// the cached contract tokens must not outlive the abandoned declaration,
// and a member function's contract must not be diagnosed again when its
// cached tokens are replayed.  Also covered
// are a contract after a well-formed one, a declaration abandoned after a
// well-formed contract, and a local function definition.
//
// The rows cover namespace scope, a local function definition and member
// functions, and parsing continues to the last declaration.

void f(int x) pre x > 0;          // expected-error {{expected '(' after 'pre'}} expected-error {{expected function body after function declarator}}
void g(int x) post x;             // expected-error {{expected '(' after 'post'}} expected-error {{expected function body after function declarator}}
void h(int x) pre(x > 0) post x;  // expected-error {{expected '(' after 'post'}} expected-error {{expected function body after function declarator}}
void i(int x) pre(x > 0) garbage; // expected-error {{expected function body after function declarator}}
void l() {
  void lf(int x) pre(x > 0) {}    // expected-error {{function definition is not allowed here}}
}

struct S {
  void m(int x) pre x > 0;        // expected-error {{expected '(' after 'pre'}} expected-error {{expected ';' at end of declaration list}}
  void n(int x) pre(x > 0) post x; // expected-error {{expected '(' after 'post'}} expected-error {{expected ';' at end of declaration list}}
};

int after = undeclared;           // expected-error {{use of undeclared identifier 'undeclared'}}
