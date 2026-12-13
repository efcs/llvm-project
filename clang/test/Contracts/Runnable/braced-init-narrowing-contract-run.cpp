// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -S -emit-llvm -o /dev/null -Xclang -verify
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-contract-violation -o %t.observe
// RUN: %t.observe
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe -O2 %libcxx_flags -Wno-contract-violation -o %t.observe2
// RUN: %t.observe2
// REQUIRES: contracts-libcxx

// The observe case of ../braced-init-narrowing-contract.cpp, run: the
// narrowing check warns once for each source whose only non-constant part is
// a contract predicate and judges it on its value, which fits.  The
// variables initialized are automatic, so their initialization is not
// manifestly constant-evaluated: the preconditions are evaluated again at
// run time, the handler is called for each violation, and execution
// continues with the value.  The constexpr variable's initializer is
// manifestly constant-evaluated: it warns once and is not checked at run
// time.
//
// The first RUN line checks the compile-time warnings through code
// generation; main checks the run-time behaviour.

#include <contracts>

static int violations;

void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violations;
}

struct R {
  int n;
};

constexpr int nc(const R &r, int o) pre(o < r.n) { return o; } // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f(int o) pre(o < 1) { return o; }                // expected-warning {{contract failed during execution of constexpr function}}
constexpr int g(int o) pre(o < 1) { return o; }                // expected-warning {{contract failed during execution of constexpr function}}

constexpr char m{g(5)};

[[gnu::noinline]] char use_nc(const R &r) {
  char x{nc(r, 3)};
  return x;
}

[[gnu::noinline]] char use_f() {
  char x{f(5)};
  return x;
}

int main() {
  R big{10}, zero{0};
  if (use_nc(big) != 3 || violations != 0)
    __builtin_abort();
  if (use_nc(zero) != 3 || violations != 1)
    __builtin_abort();
  if (use_f() != 5 || violations != 2)
    __builtin_abort();
  if (m != 5 || violations != 2)
    __builtin_abort();
}
