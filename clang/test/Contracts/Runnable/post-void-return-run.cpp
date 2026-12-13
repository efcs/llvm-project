// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %s %libcxx_flags -o %t && %t
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -O2 %s %libcxx_flags -o %t.O2 && %t.O2

// The postconditions of a function returning void are evaluated on every
// normal exit: falling off the end, an early return, a return of a void
// expression; never when it exits via an exception ([expr.call]).  Under
// observe, each failing evaluation reaches the handler once.

#include <contracts>

int violations = 0;
void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violations;
}

int g = 0;
void nothing() {}

__attribute__((noinline)) void falls_off(int x) post(g == 1) { g = x; }
__attribute__((noinline)) void early(int x) post(g == 1) {
  g = x;
  if (x == 2)
    return;
  g = 3;
}
__attribute__((noinline)) void void_expr(int x) post(g == 1) {
  g = x;
  return nothing();
}
__attribute__((noinline)) void throws(int x) post(g == 1) {
  g = x;
  if (x)
    throw x;
}

int main() {
  falls_off(1);
  falls_off(2);
  if (violations != 1)
    return 1;
  early(2); // returns with g == 2
  early(1); // falls off with g == 3
  if (violations != 3)
    return 2;
  void_expr(1);
  void_expr(5);
  if (violations != 4)
    return 3;
  try {
    throws(7);
  } catch (int) {
  }
  if (violations != 4)
    return 4;
  throws(0);
  return violations == 5 ? 0 : 5;
}
