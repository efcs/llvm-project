// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=expected,observe -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=expected,enforce -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -fsyntax-only -verify=expected,enforce -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=expected,observe -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=expected,enforce -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s

// A predicate that is not a core constant expression because it leaks an
// allocation is a contract violation in constant evaluation: under observe
// it is warned about, the allocation
// is discarded with the predicate's other effects and the evaluation
// continues, so b is a constant; under enforce and quick_enforce it is an
// error.  A predicate that frees what it allocates is fine, and one that
// leaks in a fold (k's initializer, not manifestly constant-evaluated) only
// makes the fold fail.  Both constant evaluators.

constexpr int g(int x) pre(*new int(x) == x) { // observe-warning {{contract failed}} enforce-error {{contract failed}}
  return x;
}
constexpr int b = g(1); // enforce-error {{constexpr variable 'b' must be initialized by a constant expression}}
static_assert(b == 1); // enforce-error {{static assertion expression is not an integral constant expression}}

constexpr bool freed(int x) {
  int *p = new int(x);
  bool r = *p == x;
  delete p;
  return r;
}
constexpr int h(int x) pre(freed(x)) { return x; }
static_assert(h(2) == 2);

// Two leaks in one predicate are one violation.
constexpr int two(int x) pre((new int(x), new int(x), true)) { return x; } // observe-warning {{contract failed}} enforce-error {{contract failed}}
constexpr int c = two(3); // enforce-error {{constexpr variable 'c' must be initialized by a constant expression}}
