// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s

// A result name on a postcondition of a function template whose return type
// becomes void on instantiation is a hard error when the specialization's
// contract assertions are instantiated, never a substitution failure:
// function contract assertions are not part of the immediate context
// ([dcl.contract.func]; contract assertion contents never take part in
// SFINAE).  Naming the
// specialization in an unevaluated operand does not instantiate them, so an
// overload that does so is not removed from the candidate set.

template <class T> T f() post(r : true); // expected-error {{result name 'r' cannot appear in a postcondition for a function with a void return type}}

template <class T> constexpr auto pick(int) -> decltype(f<T>(), 1) { return 1; }
template <class T> constexpr int pick(long) { return 2; }
static_assert(pick<void>(0) == 1);
static_assert(pick<int>(0) == 1);

void use() { f<void>(); }
