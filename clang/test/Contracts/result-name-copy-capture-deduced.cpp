// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A lambda in the postcondition of a function with a deduced return type
// may capture the result name by copy ([=] or [r]): the predicate is rebuilt
// after return-type deduction, so the
// result name's type is the deduced return type when the capture is formed.
// Until then a lambda in the predicate is dependent, as the
// predicate is.  Also with a by-reference capture, and in a
// function template by reference; by copy in a function template is
// result-name-copy-capture-deduced-template.cpp.

auto f() post(r : [=] { return r; }()) { return 1; }
auto g() post(r : [r] { return r > 0; }()) { return 1; }
auto k() post(r : [&] { return r > 0; }()) { return 1; }

template <class T> auto h(T t) post(r : [&] { return r > 0; }()) { return t; }
int use() { return f() + g() + k() + h(1); }

// expected-no-diagnostics
