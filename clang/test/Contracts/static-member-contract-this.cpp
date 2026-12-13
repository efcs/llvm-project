// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s

// There is no `this` in a static member function ([expr.prim.this]), and a
// contract assertion is within its declaration, so its predicates may not
// name a non-static member, implicitly or through `this`.
// An unevaluated reference to a
// non-static data member, and a static member, are fine.

struct S {
  int x;
  static int y;
  static void s1() pre(x > 0);       // expected-error {{invalid use of}}
  static void s2() pre(this->x > 0); // expected-error {{invalid use of 'this'}}
  static int s3() post(r : r == x) { return 0; } // expected-error {{invalid use of}}
  static void s4() pre(sizeof(x) > 0);
  static void s5() pre(y > 0);
  void m() pre(x > 0);
};
