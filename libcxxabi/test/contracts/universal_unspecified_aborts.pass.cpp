//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17
// XFAIL: target={{.*}}-windows{{.*}}

// A universal entry point called with nullptr (or a chain omitting the
// evaluation semantic, yielding __cxa_es_unspecified == 0x00) must fail closed
// and terminate via std::abort() after the handler returns.

#include <csignal>
#include <cstdlib>
#include <exception>

#include "support.h"

using namespace __cxxabiv1;

int calls = 0;

CONTRACTS_TEST_HANDLER() { ++calls; }

int main(int, char**) {
  std::set_terminate([] { std::_Exit(3); });
  std::signal(SIGABRT, [](int) { std::_Exit(calls == 1 ? 0 : 2); });

  __cxa_contract_violation(nullptr);
  std::_Exit(1);
}
