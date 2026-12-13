// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A lambda's requires-clause precedes its function contract specifiers, as a
// function's does.  Written after them it gets the ordering diagnostic a
// function declaration gets (contract-specifier-ordering.cpp), not "expected
// body of lambda expression",
// and the lambda's body is still parsed.

template <class T> concept C = true;

auto l = []<class T>(T) pre(true) requires C<T> {}; // expected-error {{'requires' must appear before the function contract specifiers}}
// expected-note@-1 {{function contract specifier written here}}

auto l2 = []<class T>(T x) -> T post(r : true) requires C<T> { return x; }; // expected-error {{'requires' must appear before the function contract specifiers}}
// expected-note@-1 {{function contract specifier written here}}

// A non-generic lambda: the same ordering error, and nothing else.
auto l3 = [](int x) pre(x > 0) requires true { return x; }; // expected-error {{'requires' must appear before the function contract specifiers}}
// expected-note@-1 {{function contract specifier written here}}

// Recovery: the body was parsed, so the lambdas can be called.
int use() {
  l(1);
  return l2(2) + l3(3);
}

// Controls: the right order, and a requires-clause with no contract.
auto ok = []<class T>(T x) requires C<T> pre(x > 0) { return x; };
auto ok2 = []<class T>(T x) requires C<T> { return x; };
int use_ok() { return ok(1) + ok2(2); }
