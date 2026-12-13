// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s

// Inside a contract assertion an outer variable is const-ified, and so is
// the name that initializes a lambda's by-copy capture of it: a capture of a
// class whose only copy constructor takes a non-const reference has no
// viable constructor, whether the capture is explicit or implicit, in a
// function contract specifier or a contract_assert, so it is
// rejected.

struct M {
  M();
  M(M &);
  bool ok() const;
};

void f(M value) pre([value] { return value.ok(); }()) {} // expected-error {{no matching constructor for initialization of 'M'}}
void g(M value) { contract_assert([value] { return value.ok(); }()); } // expected-error {{no matching constructor for initialization of 'M'}}
void h(M value) { contract_assert([=] { return value.ok(); }()); } // expected-error {{no matching constructor for initialization of 'M'}}

// Outside a contract assertion the same capture is fine.
void k(M value) { (void)[value] { return value.ok(); }(); }
