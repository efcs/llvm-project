//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17
// XFAIL: target={{.*}}-windows{{.*}}

// An enforce entry point calls the handler and then terminates the program
// with std::abort() when the handler returns; a terminate handler does not
// interfere.

#include <csignal>
#include <cstdint>
#include <cstdlib>
#include <exception>

#include "support.h"

using namespace __cxxabiv1;

int calls = 0;
std::uint8_t seen_kind, seen_semantic, seen_mode;

CONTRACTS_TEST_HANDLER() {
  Violation v = *static_cast<const Violation*>(violation_ptr);
  ++calls;
  seen_kind     = v.kind();
  seen_semantic = v.semantic();
  seen_mode     = v.mode();
}

void on_abort(int) {
  bool ok = calls == 1 && seen_kind == __cxa_ak_post && seen_semantic == __cxa_es_enforce &&
            seen_mode == __cxa_dm_evaluation_exception;
  std::_Exit(ok ? 0 : 2);
}

int main(int, char**) {
  std::set_terminate([] { std::_Exit(3); });
  std::signal(SIGABRT, on_abort);

  BasicBlock block = make_basic_block("file.cpp", "f", 1, 1, "x > 0");
  __cxa_contract_violation_post_enforce_ex(block.data());
}
