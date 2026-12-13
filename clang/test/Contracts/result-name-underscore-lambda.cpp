// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A lambda's postcondition result name "_" is name-independent, so it may
// share the name of a parameter "_" or of an init-capture "_"
// (result-name-underscore.cpp).
//
// Both an init-capture and a parameter named "_" are covered.

// expected-no-diagnostics

int s = [_ = 0](int y) post(_ : true) { return y; }(1);
int t = [](int _) post(_ : true) { return 1; }(1);
