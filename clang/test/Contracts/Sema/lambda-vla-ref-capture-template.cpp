// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify -Wno-vla-cxx-extension %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-llvm-only -verify -Wno-vla-cxx-extension %s
// expected-no-diagnostics

// A VLA captured by reference in a lambda in a function template, with the
// template instantiated, in C++26 and with no contract anywhere.  The VLA's
// capture proxy has a value expression that rebuilds the array from a
// {pointer, bound} capture rather than naming the closure member, and
// instantiating the lambda must leave such a capture alone, contract
// capture bookkeeping included.  All three forms are valid and accepted.
//
// Contracts are not on by default in C++26.  The first RUN line checks
// the shapes with contracts off; the second turns them on, so contract
// capture bookkeeping runs on each capture, and also generates code to
// check that code generation accepts the capture.

typedef __INTPTR_TYPE__ intptr_t;

// The report's case: explicit by-reference capture, the VLA's type named in
// the lambda body.
template <typename T> void foo(T n) {
  intptr_t buf[n];
  [&buf]() { __typeof(buf) baz; }();
}

void bar() { foo(42); }

// The capture read and written through, alongside a by-copy capture.
template <typename T> int sum(T n) {
  int buf[n];
  for (T i = 0; i < n; ++i)
    buf[i] = i;
  return [&buf, n]() {
    int s = 0;
    for (T i = 0; i < n; ++i)
      s += buf[i];
    return s;
  }();
}

int baz() { return sum(4); }

// The VLA captured implicitly, by a capture-default.
template <typename T> void bar2(T n) {
  int buf[n];
  [&]() { __typeof(buf) qux; (void)buf[0]; }();
}

void quux() { bar2(3); }
