// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// A function named in its own postcondition, evaluated during constant
// evaluation (self-name-in-own-contract.cpp).
//
// The recursion is checked with static_assert.

constexpr int rec3(const int x) post(r : x == 0 || rec3(x - 1) == r - 1) { return x; }
static_assert(rec3(3) == 3);
