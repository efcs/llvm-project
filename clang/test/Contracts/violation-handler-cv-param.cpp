// RUN: %clangxx -std=c++26 -fcontracts %libcxx_flags -fsyntax-only -Xclang -verify %s

// The replaceable contract-violation handler's parameter is exactly "lvalue
// reference to const std::contracts::contract_violation"
// ([basic.contract.handler]).  A function of that name taking a reference to
// const volatile has another parameter-type-list, so it is an overload, not
// a declaration of the handler, and is valid: defining it draws no
// diagnostic.



#include <contracts>

void handle_contract_violation(const volatile std::contracts::contract_violation &) {}

// expected-no-diagnostics

// REQUIRES: contracts-libcxx
