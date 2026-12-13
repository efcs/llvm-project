// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// A lambda in the precondition of a non-defining templated declaration -- a
// namespace-scope function template, a member function template, a member
// of a class template -- with and without instantiation.
//
// Each declaration is used once, so its precondition is instantiated;
// none of them has a definition, and nothing is diagnosed.


template <class T> void fa(T t) pre([&] { return t > 0; }());

struct SB {
  template <class T> void fb(T t) pre([&] { return t > 0; }());
};

template <class U> struct SC {
  void fc(U t) pre([t] { return t > 0; }());
};

void use(SB &b, SC<int> &c) {
  fa(1);
  b.fb(1);
  c.fc(1);
}
