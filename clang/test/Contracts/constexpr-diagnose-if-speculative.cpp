// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=expected,term -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=expected,obs %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=expected,term -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=expected,obs -fexperimental-new-constant-interpreter %s

// The condition of a diagnose_if or enable_if attribute is evaluated with the
// call's arguments.  A contract violation found there is reported, as in any
// constant expression that is part of the declaration -- an error under a
// terminating semantic, a warning under observe, once for each condition --
// and the condition keeps its value, so the semantic does not decide whether
// the attribute applies or which candidate is chosen.  Both constant
// evaluators.

constexpr int f(int x) pre(x > 0) { return x; } // #f
// term-error@#f 2 {{contract failed during execution of constexpr function}}
// obs-warning@#f 2 {{contract failed during execution of constexpr function}}

// f(0) is 0 under every semantic: the attribute does not fire.
void d(int x) __attribute__((diagnose_if(f(x), "", "warning")));
void g() { d(0); }

// With 5 it does, and there is no contract violation.
void d2(int x) __attribute__((diagnose_if(f(x) == 5, "five", "warning"))); // expected-note {{from 'diagnose_if' attribute on 'd2'}}
void g2() { d2(5); } // expected-warning {{five}}

// The enable_if candidate is viable under every semantic.
constexpr int e(int x) __attribute__((enable_if(f(x) == 0, ""))) { return 1; }
constexpr int e(long) { return 2; }
static_assert(e(0) == 1);
