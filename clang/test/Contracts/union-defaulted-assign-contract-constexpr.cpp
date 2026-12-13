// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s

// The contracts of a union's copy assignment and copy constructor defaulted
// on a later declaration are evaluated in constant evaluation: the copy of
// the object representation happens between the preconditions and the
// postconditions.  Both constant evaluators.
// Runnable/union-defaulted-copy-contract-run.cpp checks the same at run time.

union U {
  int i;
  float f;
  constexpr U(int i) : i(i) {}
  constexpr U(const U &o) pre(o.i != 4); // #ctor_pre
  constexpr U &operator=(const U &o) pre(o.i != 3) post(r : r.i != 5); // #assign
};
constexpr U::U(const U &) = default;
constexpr U &U::operator=(const U &) = default;

constexpr int assign(int v) {
  U a(1), b(v);
  a = b;
  return a.i;
}
constexpr int copy(int v) {
  U b(v);
  U a(b);
  return a.i;
}
constexpr int ok = assign(2) + copy(2);
constexpr int pre_fails = assign(3); // expected-error {{constexpr variable 'pre_fails' must be initialized by a constant expression}}
// expected-error@#assign {{contract failed}}
constexpr int post_fails = assign(5); // expected-error {{constexpr variable 'post_fails' must be initialized by a constant expression}}
// expected-error@#assign {{contract failed}}
constexpr int ctor_fails = copy(4); // expected-error {{constexpr variable 'ctor_fails' must be initialized by a constant expression}}
// expected-error@#ctor_pre {{contract failed}}
