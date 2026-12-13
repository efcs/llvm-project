//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17

// A quick_enforce violation reaching a universal entry point terminates the
// program at once, without calling the handler, and not through std::abort().

#include <csignal>
#include <cstdlib>

#include "support.h"

using namespace __cxxabiv1;

int calls = 0;

CONTRACTS_TEST_HANDLER() { ++calls; }

int main(int, char**) {
  std::signal(SIGABRT, [](int) { std::_Exit(2); });
  std::signal(SIGILL, [](int) { std::_Exit(calls == 0 ? 0 : 3); });
#ifdef SIGTRAP
  std::signal(SIGTRAP, [](int) { std::_Exit(calls == 0 ? 0 : 3); });
#endif

  BasicBlock block = make_basic_block("file.cpp", "f", 1, 1, "x > 0");
  KindBlock kinds  = make_kind_block(__cxa_ak_pre, __cxa_es_quick_enforce, __cxa_dm_predicate_false, block.get());
  __cxa_contract_violation(kinds.data());
  std::_Exit(1);
}
