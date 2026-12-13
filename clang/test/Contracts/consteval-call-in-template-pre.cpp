// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note %s
// RUN: not %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu -emit-llvm -o /dev/null %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s

// A function's preconditions and postconditions are not its function-body,
// so an immediate invocation in them does not make it immediate-escalating;
// a call to a consteval function with a non-constant argument there is
// ill-formed, in a template specialization as in a plain constexpr
// function.  The second RUN line pins that
// nothing reaches CodeGen ('not' fails on a crash).  A call in the body
// still escalates.

consteval int ce(int x) { return x; }
constexpr int nt(int x) pre(ce(x) > 0) { return x; } // expected-error {{call to consteval function 'ce' is not a constant expression}}
template <class T> constexpr int in_pre(T x) pre(ce(x) > 0) { return x; } // expected-error {{call to consteval function 'ce' is not a constant expression}}
template <class T> constexpr int in_post(T x) post(r : ce(r) > 0) { return x; } // expected-error 1+ {{call to consteval function 'ce' is not a constant expression}}
int rt(int v) { return in_pre(v) + in_post(v); }

// In the body, the call escalates in_body<int> to an immediate function.
template <class T> constexpr int in_body(T x) { return ce(x); }
consteval int use_body() { return in_body(1); }
static_assert(use_body() == 1);
