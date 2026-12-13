// RUN: %clang_cc1 -fcontracts -std=c++26 -verify %s
// expected-no-diagnostics

// The example of [dcl.contract.func] for a lambda's contracts: the predicate
// names the init-capture.

double i;
int j;
auto l1 = [i = j] pre(i > 0) {}; // OK, refers to captured int i
