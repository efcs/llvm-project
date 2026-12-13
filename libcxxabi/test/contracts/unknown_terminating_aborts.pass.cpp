//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17
// XFAIL: target={{.*}}-windows{{.*}}

// Unknown future odd extension semantics (>= 0x06, e.g. P4298 noexcept_enforce
// = 0x07 or 0x09) fail closed and terminate via std::abort() after the handler
// returns.

#include <csignal>
#include <cstdint>
#include <cstdlib>
#include <exception>

#include "support.h"

using namespace __cxxabiv1;

int calls                  = 0;
std::uint8_t seen_semantic = 0;

CONTRACTS_TEST_HANDLER() {
  ++calls;
  seen_semantic = static_cast<const Violation*>(violation_ptr)->semantic();
}

int main(int, char**) {
  std::set_terminate([] { std::_Exit(3); });
  std::signal(SIGABRT, [](int) { std::_Exit(calls == 1 && seen_semantic == 0x09 ? 0 : 2); });

  BasicBlock block = make_basic_block("file.cpp", "f", 1, 1, "x > 0");
  KindBlock kinds  = make_kind_block(__cxa_ak_pre, 0x09, __cxa_dm_predicate_false, block.get());
  __cxa_contract_violation(kinds.data());
  std::_Exit(1);
}
