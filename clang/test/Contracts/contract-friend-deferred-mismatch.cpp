// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// Two friend declarations of the same function whose contracts disagree are
// diagnosed, as every other redeclaration is.  A friend's contracts are parsed
// at the end of the class, after its declaration was merged, and are compared
// then.
//
// The second friend declaration's deferred contracts must be kept until they
// have been compared with the first's.
//
// The qualified-member form is qualified-friend-member-contract-mismatch.cpp;
// the namespace-scope control is
// contract-redecl-mismatch-namespace-control.cpp.

struct C {
  friend int f(int x) pre(x > 0); // expected-note {{contract previously specified with a non-equivalent condition}}
  friend int f(int x) pre(x < 0); // expected-error {{function redeclaration differs in contract specifier sequence}} expected-note {{in contract specified here}}
  friend int g(int x) pre(x > 0);
  friend int g(int y) pre(y > 0); // OK, the same contract
};
