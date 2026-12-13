// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// A delegating constructor may have contracts of its own, as may the target
// constructor; an out-of-line definition may omit them.  Its postcondition
// may name members (only a constructor's precondition may not).

struct Deleg {
  int v;
  Deleg(const int x) pre(x >= 0) post(v == x) : v(x) {}
  Deleg() pre(true) post(v == 0) : Deleg(0) {}
  Deleg(const char *) post(v == 1);
  Deleg(double d) pre(d >= 0);
};

Deleg::Deleg(const char *) : Deleg(1) {}
Deleg::Deleg(double d) pre(d >= 0) : Deleg(static_cast<int>(d)) {}
