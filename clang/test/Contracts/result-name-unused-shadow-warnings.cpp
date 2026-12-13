// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -Wunused -Wshadow-all -verify -verify-ignore-unexpected=note %s

// A result name the predicate never uses draws -Wunused, and one that hides
// a declaration of an enclosing scope draws -Wshadow, as a structured binding
// does.  [[maybe_unused]] and
// the name-independent `_` keep -Wunused quiet; an unevaluated use is a use.

int f() post(r : true); // expected-warning {{unused variable 'r'}}
int f2() post(r : true) { return 1; } // expected-warning {{unused variable 'r'}}
int f3() post(r [[maybe_unused]] : true);
int f4() post(_ : true);
int f5() post(r : sizeof(r) > 0);
int f6() post(r : r > 0);

int g;
int h() post(g : g > 0); // expected-warning {{declaration shadows a variable in the global namespace}}

struct S {
  int m;
  int k() post(m : m > 0); // expected-warning {{declaration shadows a field of 'S'}}
};
