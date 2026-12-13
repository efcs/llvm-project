// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A deduction guide is not a function declaration, and its grammar has no
// function-contract-specifier-seq ([temp.deduct.guide]), so one is
// rejected.

template <class T> struct A { A(T); };
A(int) -> A<int> pre(true); // expected-error {{a deduction guide cannot have a function-contract-specifier}}
template <class T> A(T *) -> A<T> post(true); // expected-error {{a deduction guide cannot have a function-contract-specifier}}
