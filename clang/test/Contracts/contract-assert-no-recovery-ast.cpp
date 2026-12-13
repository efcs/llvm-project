// RUN: %clang_cc1 -std=c++26 -fcontracts -fno-recovery-ast -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A contract assertion whose predicate fails to parse or to build is kept as
// an invalid assertion, and its condition must not be null: with
// -fno-recovery-ast there is no RecoveryExpr to stand in for it, which used
// to reach ContractStmt::setCondition as a null condition and assert
// there.  The error alone is reported, with recovery AST or without.

void f(int x) {
  contract_assert(x > ); // expected-error {{expected expression}}
  contract_assert(undeclared_name); // expected-error {{use of undeclared identifier 'undeclared_name'}}
}

void g(int x) pre(x > ); // expected-error {{expected expression}}
int h(int x) post(r : r < ); // expected-error {{expected expression}}
void k(int x) pre(x > ) {} // expected-error {{expected expression}}

struct S {
  void m(int x) pre(x + ); // expected-error {{expected expression}}
};

template <class T> void t(T x) pre(x > ) { contract_assert(x < ); } // expected-error 2 {{expected expression}}
void use() { t(1); }
