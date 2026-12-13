// RUN: %clangxx -fcontracts -std=c++26 -fcontract-evaluation-semantic=observe %libcxx_flags %s -o %t
// RUN: %t

// The smallest end-to-end run: a precondition, a postcondition and an
// assertion are each evaluated exactly once, and none is violated.

#include <contracts>

int count = 0;
bool counter(bool value) {
  ++count;
  return value;
}

void test(const int x) pre(counter(x)) post(counter(x)) { contract_assert(counter(x)); }

int main() {
  test(1);
  if (!(count == 3))
    __builtin_abort();
}
