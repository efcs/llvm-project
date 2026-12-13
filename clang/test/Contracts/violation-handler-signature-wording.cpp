// RUN: %clangxx -std=c++26 -fcontracts %libcxx_flags -fsyntax-only -Xclang -verify -DCASE_INLINE %s
// RUN: %clangxx -std=c++26 -fcontracts %libcxx_flags -fsyntax-only -Xclang -verify -DCASE_RETURN %s
// RUN: %clangxx -std=c++26 -fcontracts %libcxx_flags -fsyntax-only -Xclang -verify -DCASE_C_LINKAGE %s

// The wording of each diagnostic for a declaration of the replaceable
// contract-violation handler, ::handle_contract_violation(const
// std::contracts::contract_violation&), that cannot replace it
// ([dcl.fct.def.replace]).  A function of that name with another
// parameter-type-list is an unrelated overload, not checked
// (violation-handler-unrelated-overloads.cpp).  Each case is its own run,
// since the declarations conflict.

#include <contracts>

using std::contracts::contract_violation;

#ifdef CASE_INLINE
inline void handle_contract_violation(const contract_violation &) {} // expected-error {{'::handle_contract_violation' must not be declared 'inline'}}
#endif
#ifdef CASE_RETURN
int handle_contract_violation(const contract_violation &); // expected-error {{'::handle_contract_violation' must return 'void'}}
#endif
#ifdef CASE_C_LINKAGE
extern "C" void handle_contract_violation(const contract_violation &); // expected-error {{'::handle_contract_violation' must have C++ language linkage}}
#endif

// REQUIRES: contracts-libcxx
