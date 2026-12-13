// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// In a lambda that captures a result name by copy, decltype((r)) is the type
// of an access to the capture's member, as for any captured local entity
// ([expr.prim.lambda.capture]): const in a non-mutable lambda.

int f() post(r : [r] {
  static_assert(__is_same(decltype((r)), const int &));
  static_assert(__is_same(decltype(r), int));
  return true;
}()) {
  return 1;
}

// expected-no-diagnostics
