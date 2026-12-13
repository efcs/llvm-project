// RUN: %clang_cc1 -fcontracts -std=c++26 -verify %s

// The examples of [dcl.contract.func]: access in a predicate.  Those for a
// lambda's contracts are decl.contract.func-lambda.cpp, and those for the
// parameters a postcondition odr-uses decl.contract.func-params.cpp.

class X {
private:
  int m; // expected-note {{declared private here}}

public:
  void f() pre(m > 0);             // OK
  friend void g(X x) pre(x.m > 0); // OK
};
void h(X x) pre(x.m > 0); // expected-error {{'m' is a private member}}
