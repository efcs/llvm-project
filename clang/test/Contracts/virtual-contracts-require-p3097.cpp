// Without -fcontracts-p3097 a contract on a virtual function is rejected, as
// [dcl.contract.func] requires, and a note names the flag that allows it
// (P3097).  The base rule alone is Sema/contract-on-virtual-function.cpp.
// An override that declares no contract of its own is not diagnosed:
// only the contract on the virtual function is.
//
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

struct B {
  virtual void f(int x) pre(x > 0); // expected-error {{virtual function 'f' cannot have a function-contract-specifier}} expected-note {{'-fcontracts-p3097' allows contracts on virtual functions}}
};

struct D : B {
  void f(int x) override; // no contract here: fine
};
