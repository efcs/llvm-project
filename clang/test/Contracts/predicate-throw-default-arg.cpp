// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t && %t

// A predicate that can throw only through a callee's default argument is emitted with the
// evaluation_exception try/catch, so the exception reaches the violation
// handler instead of escaping the function.
//
// The handler counts evaluation_exception reports; nothing escapes f.

#include <contracts>
#include <new>
#include <typeinfo>

static int handled = 0;
void handle_contract_violation(const std::contracts::contract_violation &v) {
  if (v.detection_mode() ==
      std::contracts::detection_mode::evaluation_exception)
    ++handled;
}

int thrower() { throw 2; }
bool check(int, int = thrower()) noexcept { return true; }
bool f(int x) pre(check(x)) { return true; }

int main() {
  int escaped = 0;
  try { f(-1); } catch (...) { escaped = 1; }
  if (handled != 1 || escaped != 0)
    __builtin_abort();
}

// REQUIRES: contracts-libcxx, native
