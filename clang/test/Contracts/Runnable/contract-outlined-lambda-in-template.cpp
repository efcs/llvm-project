// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %s %libcxx_flags -o %t && %t

// The checks of lambdas, generic and not, in a function template: the
// precondition and postcondition of a lambda whose parameter type is the
// template parameter, and the precondition of a generic lambda, are
// instantiated with the function template and evaluated at run time.  A call
// that satisfies them reports no contract violation; one that violates both
// preconditions reports two.

#include <contracts>

int violations;

void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violations;
}

template <class T> int t(T v) {
  auto l = [](T x) pre(x > 0) post(r: r == 1) { return 1; };
  auto g = [](auto x) pre(x > 0) { return 1; };
  return l(v) + g(v);
}

int main() {
  t(1);
  if (violations != 0)
    __builtin_abort();
  t(0);
  if (violations != 2)
    __builtin_abort();
}
