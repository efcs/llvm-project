// RUN: %clang_cc1 -std=c17 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c23 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// Contracts are a C++ feature.  Passing -fcontracts to the frontend in C
// must not turn their spellings into keywords: `pre` and `post` stay
// ordinary identifiers and `contract_assert` is not reserved.

int contract_assert;
int pre;
int post;

int pre_fn(int pre) { return pre; }
int post_fn(int post, int pre) { return post + pre; }

void use_contract_spellings(void) {
  ++contract_assert;
  ++pre;
  ++post;
}
