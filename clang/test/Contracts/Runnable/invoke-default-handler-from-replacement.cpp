// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t 2>&1 | FileCheck %s

// A replacement violation handler may forward to the default one with
// std::contracts::invoke_default_contract_violation_handler, which reports
// the violation as the default handler does; under observe execution then
// continues.

#include <contracts>
#include <cstdio>

int handler_calls = 0;

void handle_contract_violation(const std::contracts::contract_violation &v) {
  ++handler_calls;
  std::contracts::invoke_default_contract_violation_handler(v);
}

int main() {
  contract_assert(handler_calls != 0);
  std::fflush(stderr);
  std::printf("calls=%d\n", handler_calls);
}

// CHECK: invoke-default-handler-from-replacement.cpp:{{[0-9]+}}: {{.*}}handler_calls != 0
// CHECK: calls=1
