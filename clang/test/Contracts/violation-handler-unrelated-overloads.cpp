// RUN: %clangxx -std=c++26 -fcontracts %libcxx_flags -fsyntax-only -Xclang -verify %s

// [dcl.fct.def.replace] constrains only a declaration of the replaceable
// function, ::handle_contract_violation(const
// std::contracts::contract_violation&).  A function of that name with any
// other parameter-type-list is an overload -- a different function, and the
// name is not reserved -- so it is valid, and none is checked as the
// handler.  A declaration of the
// replaceable function is still checked (return type here; inline, C
// language linkage, deletion in violation-handler-signature-wording.cpp and
// deleted-violation-handler.cpp).  noexcept and noexcept(false) are both a
// replacement (noexcept-violation-handler.cpp).

#include <contracts>

using std::contracts::contract_violation;

int handle_contract_violation(int);
void handle_contract_violation(double, int);
void handle_contract_violation();
void handle_contract_violation(const contract_violation &, int);
void handle_contract_violation(contract_violation &);
void handle_contract_violation(contract_violation &&);
void handle_contract_violation(const contract_violation *);
inline void handle_contract_violation(const int &) {}

int handle_contract_violation(const contract_violation &); // expected-error {{'::handle_contract_violation' must return 'void'}}

// REQUIRES: contracts-libcxx
