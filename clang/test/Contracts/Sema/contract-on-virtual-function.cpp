// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s

// [dcl.contract.func]: a virtual function shall not have a
// function-contract-specifier-seq, whether it is declared virtual or is
// virtual because it overrides, and whether or not it is pure.  A member of a
// class template is diagnosed once, for the pattern.

struct B {
  virtual void f(int x) pre(x > 0); // expected-error {{virtual function 'f' cannot have a function-contract-specifier}}
  virtual void p() pre(true) = 0; // expected-error {{virtual function 'p' cannot have a function-contract-specifier}}
  virtual ~B() post(true); // expected-error {{virtual function '~B' cannot have a function-contract-specifier}}
  void h(int x) pre(x > 0); // OK, not virtual
  virtual void g() = 0;
};

struct D : B {
  void f(int x) override; // OK, no contract
  void g() override post(true); // expected-error {{virtual function 'g' cannot have a function-contract-specifier}}
  void p() override {}
};

template <class T> struct S : B {
  void g() override pre(sizeof(T) > 0) {} // expected-error {{virtual function 'g' cannot have a function-contract-specifier}}
  void p() override {}
};
S<int> s;
