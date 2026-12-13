// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu -fsyntax-only -verify %s

// A naked function has no prologue or epilogue in which to evaluate a
// contract assertion, and its parameters cannot be named outside inline
// assembly, so a function contract specifier on one is diagnosed
// -- on the declaration that
// introduces them, or on a later one that adds the attribute.

__attribute__((naked)) void f(int x) pre(x > 0) { // expected-error {{naked function 'f' cannot have a function-contract-specifier}}
  __asm__("ret");
}

void g(int x) pre(x > 0);
__attribute__((naked)) void g(int x) { // expected-error {{naked function 'g' cannot have a function-contract-specifier}}
  __asm__("ret");
}

__attribute__((naked)) void h(int x) { __asm__("ret"); }
