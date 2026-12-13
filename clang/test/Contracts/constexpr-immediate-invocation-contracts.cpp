// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=ignore -verify=expected,ignore %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=observe -verify=expected,observe %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=enforce -verify=expected,enforce %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=observe -verify=expected,observe %s -fexperimental-new-constant-interpreter
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=enforce -verify=expected,enforce %s -fexperimental-new-constant-interpreter

// An immediate invocation is manifestly constant-evaluated, so the contract
// assertions it evaluates are checked during translation: a call to a
// consteval function with contracts, from a non-constant context and in the
// initializer of a variable with static storage duration; `if consteval`;
// and __builtin_is_constant_evaluated() in a predicate.  A contract violation
// does not make the immediate invocation non-constant, so it never makes the
// enclosing function an immediate function (only a non-constant argument
// does).

// ignore-no-diagnostics

consteval int cv(int x) pre(x > 0) post(r : r < 10) { return x; } // #cv-pre #cv-post

void runtime_function(int n) {
  int ok = cv(1);
  int a = cv(0);
  // observe-warning@#cv-pre {{contract failed during execution of constexpr function}}
  // enforce-error@-2 {{call to consteval function 'cv' is not a constant expression}}
  // enforce-error@#cv-pre {{contract failed during execution of constexpr function}}
  // enforce-note@-4 {{in call to 'cv(0)'}}
  int b = cv(10);
  // observe-warning@#cv-post {{contract failed during execution of constexpr function}}
  // enforce-error@-2 {{call to consteval function 'cv' is not a constant expression}}
  // enforce-error@#cv-post {{contract failed during execution of constexpr function}}
  // enforce-note@-4 {{in call to 'cv(10)'}}
}

int global = cv(0); // #global
// observe-warning@#cv-pre {{contract failed during execution of constexpr function}}
// enforce-error@#global {{initialization of constant-initialized variable failed}}
// enforce-note@#global {{initializer is constant when evaluated with 'ignore' contract evaluation semantic}}
// enforce-error@#cv-pre {{contract failed during execution of constexpr function}}
// enforce-note@#global {{in call to 'cv(0)'}}

namespace escalation {
// The immediate invocation is evaluated for the template and again for its
// instantiation (under observe the identical warning is reported once).
template <class T> constexpr int not_escalating(T) { return cv(0); } // #not-escalating
// observe-warning@#cv-pre {{contract failed during execution of constexpr function}}
// enforce-error@#not-escalating 2 {{call to consteval function 'cv' is not a constant expression}}
// enforce-error@#cv-pre 2 {{contract failed during execution of constexpr function}}
// enforce-note@#not-escalating 2 {{in call to 'cv(0)'}}
int (*pointer)(int) = &not_escalating<int>;
// enforce-note@-1 {{in instantiation of function template specialization 'escalation::not_escalating<int>' requested here}}

template <class T> constexpr int escalating(T t) { return cv(t); } // #escalating
int a = escalating(1);
int b = escalating(0); // #b
// observe-warning@#cv-pre {{contract failed during execution of constexpr function}}
// enforce-error@#b {{initialization of constant-initialized variable failed}}
// enforce-note@#b {{initializer is constant when evaluated with 'ignore' contract evaluation semantic}}
// enforce-error@#cv-pre {{contract failed during execution of constexpr function}}
// enforce-note@#escalating {{in call to 'cv(0)'}}
// enforce-note@#b {{in call to 'escalating<int>(0)'}}
} // namespace escalation

namespace consteval_if {
constexpr int f(int x) {
  if consteval {
    contract_assert(x > 0); // #consteval-if
  }
  return x;
}
constexpr int a = f(0); // #a
// observe-warning@#consteval-if {{contract failed during execution of constexpr function}}
// enforce-error@#a {{constexpr variable 'a' must be initialized by a constant expression}}
// enforce-error@#consteval-if {{contract failed during execution of constexpr function}}
// enforce-note@#a {{in call to 'f(0)'}}
int runtime(int x) { return f(x) + f(0); }

constexpr int g(int x) pre(__builtin_is_constant_evaluated()) { return x; }
constexpr int b = g(1);
static_assert(g(1) == 1);
} // namespace consteval_if

namespace initializer {
consteval int ce(int x) post(r : r > 0) { return x; } // #ce
int u = ce(0); // #u
// observe-warning@#ce {{contract failed during execution of constexpr function}}
// enforce-error@#u {{initialization of constant-initialized variable failed}}
// enforce-note@#u {{initializer is constant when evaluated with 'ignore' contract evaluation semantic}}
// enforce-error@#ce {{contract failed during execution of constexpr function}}
// enforce-note@#u {{in call to 'ce(0)'}}
int u2 = ce(0) + ce(1); // #u2
// observe-warning@#ce {{contract failed during execution of constexpr function}}
// enforce-error@#u2 {{initialization of constant-initialized variable failed}}
// enforce-note@#u2 {{initializer is constant when evaluated with 'ignore' contract evaluation semantic}}
// enforce-error@#ce {{contract failed during execution of constexpr function}}
// enforce-note@#u2 {{in call to 'ce(0)'}}
int fine = ce(1);
} // namespace initializer
