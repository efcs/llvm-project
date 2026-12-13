// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// [dcl.contract.func]: a deleted function, and a function defaulted on its
// first declaration, shall not have a function-contract-specifier-seq; both
// are diagnosed.  (The paragraph's virtual-function case is
// Sema/contract-on-virtual-function.cpp.)
//
// T, defaulted on a later declaration, is the control.

void del(int x) pre(x > 0) = delete; // expected-error {{deleted function 'del' cannot have a function-contract-specifier}}

struct S {
  S() pre(true) = default;           // expected-error {{function 'S' defaulted on its first declaration cannot have a function-contract-specifier}}
};

// Control: defaulted on a later declaration; the contract is on the first.
struct T {
  T() pre(true);
};
T::T() = default;
