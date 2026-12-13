// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A generic lambda copy-capturing the result name inside the postcondition
// of a lambda whose return type is deduced is valid.  The generic lambda is
// dependent until the postcondition is rebuilt with the deduced type; called
// before that, its instantiation looked for the result name in the wrong
// scope.

auto lam = [](const int v) post(r : [r](auto q) { return r == q; }(v)) {
  return v;
};
auto lam2 = [](const int v) post(r : [&](auto q) { return r == q; }(v)) {
  return v;
};
int use() { return lam(1) + lam2(2); }

// expected-no-diagnostics
