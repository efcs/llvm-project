//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17
// UNSUPPORTED: no-exceptions
// XFAIL: target={{.*}}-windows{{.*}}

// Even when called through the non-_noexcept universal entry point
// __cxa_contract_violation, a noexcept semantic (P4298 noexcept_observe /
// noexcept_enforce) enforces the noexcept barrier and calls std::terminate()
// with the exception still active if the handler throws.

#include <csignal>
#include <cstdlib>
#include <exception>

#include "support.h"

using namespace __cxxabiv1;

int calls = 0;

CONTRACTS_TEST_HANDLER() {
  ++calls;
  throw 99;
}

int main(int, char**) {
  std::signal(SIGABRT, [](int) { std::_Exit(2); });
  std::set_terminate([] {
    bool ok = calls == 1 && std::current_exception() != nullptr;
    if (ok) {
      try {
        std::rethrow_exception(std::current_exception());
      } catch (int i) {
        ok = i == 99;
      } catch (...) {
        ok = false;
      }
    }
    std::_Exit(ok ? 0 : 3);
  });

  BasicBlock block = make_basic_block("file.cpp", "f", 1, 1, "x > 0");
  KindBlock kinds  = make_kind_block(__cxa_ak_pre, __cxa_es_noexcept_observe, __cxa_dm_predicate_false, block.get());
  __cxa_contract_violation(kinds.data());
  std::_Exit(1);
}
