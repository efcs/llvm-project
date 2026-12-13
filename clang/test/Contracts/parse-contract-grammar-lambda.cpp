// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify -fcontracts %s
// expected-no-diagnostics

// Parsing a lambda's contract-specifiers, after the parameter list and after
// a trailing return type (parse-contract-grammar.cpp).

namespace parsing_lambda_test {
  auto f1 = [] (int x)
    pre(x > 0) { return x * x; };

  auto f2 = [] (int x) -> int
    pre(x > 0) { return x * x; };
}
