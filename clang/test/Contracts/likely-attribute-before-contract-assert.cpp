// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// An assertion statement is a statement, so an attribute-specifier-seq may
// precede it and appertains to it ([stmt.pre]): [[likely]] and
// [[unlikely]] apply as to any statement, and an attribute that cannot apply
// to a statement is diagnosed as for any statement.  That the assertion is
// still evaluated is likely-attribute-before-contract-assert-eval.cpp.

void f(int x) {
  [[likely]] contract_assert(x > 0);
}

void g(int x) {
  if (x)
    [[unlikely]] contract_assert(x > 1);
  else
    [[likely]] [[]] contract_assert(x == 0);
}

void h(int x) {
  [[noreturn]] contract_assert(x > 0); // expected-error {{'noreturn' attribute cannot be applied to a statement}}
}

// The assertion's own attribute-specifier-seq still follows the keyword.
void k(int x) {
  [[likely]] contract_assert [[]] (x > 0);
}
