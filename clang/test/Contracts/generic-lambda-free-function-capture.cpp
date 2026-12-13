// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t && %t

// A generic lambda in a free function's contract captures the parameter or
// result name it names, although the contract is parsed off the declarator,
// before those are reparented onto the function.
//
// Both predicates hold, so the handler is never called.

#include <contracts>

static int handled = 0;
void handle_contract_violation(const std::contracts::contract_violation &) {
  ++handled;
}

int h(int x) pre([&](auto k) { return x + k; }(1) == 6) { return x; }
int f() post(r: [&](auto k) { return r + k; }(1) == 6) { return 5; }

int main() {
  h(5);
  f();
  if (handled != 0)
    __builtin_abort();
}

// REQUIRES: contracts-libcxx, native
