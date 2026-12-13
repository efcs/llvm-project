// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// The attribute-specifier-seq after `pre`, `post` or `contract_assert`
// appertains to the contract assertion ([dcl.contract.func],
// [stmt.contract.assert]).  No standard attribute appertains to one, so each
// is diagnosed where it is written; an unknown attribute is ignored with a
// warning, as anywhere else, and an empty attribute-specifier is fine.

void f1(int x) pre [[maybe_unused]] (x > 0); // expected-error {{'maybe_unused' attribute cannot be applied to a statement}}
void f2(int x) pre [[deprecated]] (x > 0); // expected-error {{'deprecated' attribute cannot be applied to a statement}}
void f3(int x) pre [[nodiscard]] (x > 0); // expected-error {{'nodiscard' attribute cannot be applied to a statement}}
void f4(int x) pre [[gnu::unused]] (x > 0); // expected-error {{'gnu::unused' attribute cannot be applied to a statement}}
int f5(int x) post [[noreturn]] (r : r > 0); // expected-error {{'noreturn' attribute cannot be applied to a statement}}
void f6(int x) pre [[assume(x > 0)]] (x > 0); // expected-error {{'assume' attribute only applies to empty statements}}
void f7(int x) pre [[fallthrough]] (x > 0); // expected-error {{'fallthrough' attribute only applies to empty statements}}

int unknown(int x) pre [[foo::bar]] (x > 0); // expected-warning {{unknown attribute 'foo::bar' ignored}}
int empty(int x) pre [[]] (x > 0) post [[]] (r : r > 0);

void g(int x) {
  contract_assert [[maybe_unused]] (x > 0); // expected-error {{'maybe_unused' attribute cannot be applied to a statement}}
  contract_assert [[deprecated]] (x > 0); // expected-error {{'deprecated' attribute cannot be applied to a statement}}
  contract_assert [[nodiscard]] (x > 0); // expected-error {{'nodiscard' attribute cannot be applied to a statement}}
  contract_assert [[foo::bar]] (x > 0); // expected-warning {{unknown attribute 'foo::bar' ignored}}
  contract_assert [[]] (x > 0);
}
