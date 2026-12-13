// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify=expected %s -fcontracts

// expected-no-diagnostics

// The `__pre`, `__post` and `__contract_assert` spellings on a lambda's own
// declarator, where they must be accepted as the standard spellings are
// (alternative-keywords.cpp has the other declarators).

void in_lambda(const int x) {
  auto l = [](const int y) __pre(y > 0) __post(y > 0) {
    __contract_assert(y > 0);
    return y;
  };
  (void)l(x);
}
