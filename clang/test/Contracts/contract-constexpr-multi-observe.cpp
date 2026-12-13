// RUN: %clangxx -std=c++26 %s -fcontracts \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -fsyntax-only \
// RUN:   2>&1 | FileCheck %s

// In constant evaluation, every non-terminating (observe) contract violation is
// reported, not just the first.  This guards against an evaluator that
// keeps only one pending violation.
// The diagnostics are matched with FileCheck.

#include <contracts>

// Three observe violations in one constant evaluation; all three are reported
// (each contract_assert is const-but-false) and evaluation continues.
// CHECK-COUNT-3: contract failed during execution of constexpr function
constexpr int f(int a, int b, int c) {
  contract_assert(a > 0);
  contract_assert(b > 0);
  contract_assert(c > 0);
  return a + b + c;
}

constexpr int bad = f(-1, -2, -3);

// REQUIRES: contracts-libcxx
