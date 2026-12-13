// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -triple x86_64-linux-gnu -emit-llvm -o /dev/null -DCODEGEN %s

// A contract assertion does not declare ::handle_contract_violation, nor make
// any declaration of it visible to the program: the name is undeclared unless
// the program declares it.  Generating the code that calls the
// contract-violation runtime declares nothing either.

int f1(int x) pre(x > 0);
void f2(int x) { contract_assert(x > 0); }
int f3(int x) pre(x > 0) { return x; }

#ifndef CODEGEN
auto *handler = &handle_contract_violation; // expected-error {{use of undeclared identifier 'handle_contract_violation'}}
#endif
