// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// An explicit instantiation declares a specialization, which is not a first
// declaration, so it cannot have function contract specifiers of its own
// ([dcl.contract.func], [temp.explicit]).  The instantiation is still
// performed.

template <class T> T f(const T x) pre(x > T(0)) { return x; }

template int f<int>(const int x) pre(x > 1); // expected-error {{'pre' cannot appear on an explicit instantiation}}
extern template long f<long>(const long x) pre(x > 1); // expected-error {{'pre' cannot appear on an explicit instantiation}}
template char f<char>(const char x) post(r : r > 0) pre(true); // expected-error {{'post' cannot appear on an explicit instantiation}}

template <class T> struct S {
  T m(const T x) pre(x > T(0)) { return x; }
  static T sm(const T x) pre(x > T(0)) { return x; }
};
template int S<int>::m(const int x) pre(x > 0); // expected-error {{'pre' cannot appear on an explicit instantiation}}
template int S<int>::sm(const int x) pre(x > 0); // expected-error {{'pre' cannot appear on an explicit instantiation}}
template struct S<long>;

template unsigned f<unsigned>(const unsigned x);
template unsigned S<unsigned>::m(const unsigned x);
unsigned use(unsigned u) { return f(u) + S<unsigned>().m(u) + f<int>(1); }
