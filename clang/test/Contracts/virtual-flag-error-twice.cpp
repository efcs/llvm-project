// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// For a member of a class template that is virtual at its definition,
// "virtual function 'f' cannot have a function-contract-specifier" is issued once,
// for the pattern, not again for the instantiation.



struct B { virtual void f(int) = 0; };
template <class T> struct S : B {
  T m = 0;
  void f(int x) override pre(x > m) {} // expected-error {{virtual function 'f' cannot have a function-contract-specifier}} expected-note {{'-fcontracts-p3097' allows contracts on virtual functions}}
};
void use() {
  S<int> s;
  s.f(1);
}
