// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// Without -fcontracts-p3097, a contract on a virtual function -- a base's, or
// an override's -- is an error.

struct Base {
  virtual void f() pre(true); // expected-error {{virtual function 'f' cannot have a function-contract-specifier}} expected-note {{'-fcontracts-p3097' allows contracts on virtual functions}}
};

struct Child : Base {
  void f() override pre(true); // expected-error {{virtual function 'f' cannot have a function-contract-specifier}} expected-note {{'-fcontracts-p3097' allows contracts on virtual functions}}
};
