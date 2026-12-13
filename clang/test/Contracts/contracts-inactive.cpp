// Without -fcontracts the facility is inactive: __cpp_contracts is undefined and
// pre/post are ordinary identifiers.  contract_assert is a keyword in C++26
// all the same (contract-assert-keyword-cxx26-no-contracts.cpp).
// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify %s
// expected-no-diagnostics

#if defined(__cpp_contracts)
#error "__cpp_contracts must be undefined without -fcontracts"
#endif

int pre = 1;
int post = 2;
int use() { return pre + post; }
