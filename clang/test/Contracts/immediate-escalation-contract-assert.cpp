// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A contract_assert is a statement of the function body, so an
// immediate-escalating expression in its predicate makes an
// immediate-escalating function (a constexpr function template
// specialization, or a lambda's call operator) an immediate function, as
// anywhere else in the body ([expr.const]).  A function's own preconditions
// and postconditions are not its body and never escalate it, also for a
// lambda: the call is then simply not a constant expression.

consteval int ce(int x) { return x; }

template <class T> constexpr int in_assert(T x) { contract_assert(ce(x) > 0); return x; } // #in_assert
static_assert(in_assert(1) == 1);
template <class T> constexpr int lam_body(T x) { return [&] { contract_assert(ce(x) > 0); return x; }(); } // #lam_body
static_assert(lam_body(1) == 1);

int runtime(int v) { // #runtime
  int c = in_assert(v); // expected-error {{call to immediate function 'in_assert<int>' is not a constant expression}}
  // expected-note@#in_assert {{'in_assert<int>' is an immediate function because its body contains a call to a consteval function 'ce' and that call is not a constant expression}}
  // expected-note@-2 {{function parameter 'v' with unknown value cannot be used in a constant expression}}
  // expected-note@#runtime {{declared here}}
  int f = [](int x) { contract_assert(ce(x) > 0); return x; }(v); // expected-error {{call to immediate function 'runtime(int)::(lambda)::operator()' is not a constant expression}}
  // expected-note@-1 {{function parameter 'v' with unknown value cannot be used in a constant expression}}
  // expected-note@#runtime {{declared here}}
  int g = [](int x) pre(ce(x) > 0) { return x; }(v); // expected-error {{call to consteval function 'ce' is not a constant expression}}
  // expected-note@-1 {{function parameter 'x' with unknown value cannot be used in a constant expression}}
  // expected-note@-2 {{declared here}}
  int h = lam_body(v); // expected-error {{call to immediate function 'lam_body<int>' is not a constant expression}}
  // expected-note@#lam_body {{'lam_body<int>' is an immediate function because its body evaluates the address of an immediate function 'operator()'}}
  // expected-note@-2 {{function parameter 'v' with unknown value cannot be used in a constant expression}}
  // expected-note@#runtime {{declared here}}
  return c + f + g + h;
}

int (*fp)(int) = in_assert<int>; // expected-error {{cannot take address of immediate function 'in_assert<int>' outside of an immediate invocation}}
// expected-note@#in_assert {{declared here}}
// expected-note@#in_assert {{'in_assert<int>' is an immediate function because its body contains a call to a consteval function 'ce' and that call is not a constant expression}}

// A non-template constexpr function is not immediate-escalating.
constexpr int plain(int x) { contract_assert(ce(x) > 0); return x; } // expected-error {{call to consteval function 'ce' is not a constant expression}}
// expected-note@-1 {{function parameter 'x' with unknown value cannot be used in a constant expression}}
// expected-note@-2 {{declared here}}
