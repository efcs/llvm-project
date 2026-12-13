// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// The likelihood attributes may be applied only to labels and statements
// ([dcl.attr.likelihood]).  The attribute-specifier-seq after a contract
// keyword appertains to the contract assertion, so [[likely]] or
// [[unlikely]] there is ignored with a warning rather than accepted
// silently.  Written
// before contract_assert they appertain to the statement and are fine
// (likely-attribute-before-contract-assert.cpp).

void f(int x) pre [[likely]] (x > 0);          // expected-warning {{'likely' attribute ignored}}
void g(const int x) post [[unlikely]] (x > 0); // expected-warning {{'unlikely' attribute ignored}}

void h(int x) {
  contract_assert [[likely]] (x > 0); // expected-warning {{'likely' attribute ignored}}
  [[unlikely]] contract_assert(x > 1);
}
