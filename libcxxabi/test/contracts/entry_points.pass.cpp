//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17

// FIXME: the runtime cannot find a replacement handler across DLL boundaries
// on Windows, where the default handler is always used.
// XFAIL: target={{.*}}-windows{{.*}}

// Each observe entry point calls the program's replacement handler with the
// kind, semantic and detection mode its name says, prepended to the chain it
// is called with, and returns; the universal ones read them from the chain.

#include <cassert>
#include <cstdint>
#include <cstring>

#include "support.h"

using namespace __cxxabiv1;

// What the handler saw: the chain lives only as long as the call.
struct Seen {
  std::uint8_t kind, semantic, mode;
  const char* comment;
  unsigned line, column;
};

int calls = 0;
Seen last;

CONTRACTS_TEST_HANDLER() {
  const Violation& v = *static_cast<const Violation*>(violation_ptr);
  ++calls;
  last = {v.kind(), v.semantic(), v.mode(), v.comment(), v.location() ? v.location()->__line_ : 0,
          v.location() ? v.location()->__column_ : 0};
}

void check(void (*entry)(const void*), std::uint8_t kind, std::uint8_t mode) {
  BasicBlock block = make_basic_block("file.cpp", "int f(int)", 42, 7, "x > 0");
  int before       = calls;
  entry(block.data());
  assert(calls == before + 1);
  assert(last.kind == kind);
  assert(last.semantic == __cxa_es_observe);
  assert(last.mode == mode);
  // The compiler-emitted block is still in the chain.
  assert(std::strcmp(last.comment, "x > 0") == 0);
  assert(last.line == 42 && last.column == 7);
}

void check_noexcept(void (*entry)(const void*) noexcept, std::uint8_t kind, std::uint8_t mode) {
  check(entry, kind, mode);
}

int main(int, char**) {
  check(__cxa_contract_violation_pre_observe_pf, __cxa_ak_pre, __cxa_dm_predicate_false);
  check(__cxa_contract_violation_pre_observe_ex, __cxa_ak_pre, __cxa_dm_evaluation_exception);
  check(__cxa_contract_violation_post_observe_pf, __cxa_ak_post, __cxa_dm_predicate_false);
  check(__cxa_contract_violation_post_observe_ex, __cxa_ak_post, __cxa_dm_evaluation_exception);
  check(__cxa_contract_violation_assert_observe_pf, __cxa_ak_assert, __cxa_dm_predicate_false);
  check(__cxa_contract_violation_assert_observe_ex, __cxa_ak_assert, __cxa_dm_evaluation_exception);
  check_noexcept(__cxa_contract_violation_pre_observe_pf_noexcept, __cxa_ak_pre, __cxa_dm_predicate_false);
  check_noexcept(__cxa_contract_violation_pre_observe_ex_noexcept, __cxa_ak_pre, __cxa_dm_evaluation_exception);
  check_noexcept(__cxa_contract_violation_post_observe_pf_noexcept, __cxa_ak_post, __cxa_dm_predicate_false);
  check_noexcept(__cxa_contract_violation_post_observe_ex_noexcept, __cxa_ak_post, __cxa_dm_evaluation_exception);
  check_noexcept(__cxa_contract_violation_assert_observe_pf_noexcept, __cxa_ak_assert, __cxa_dm_predicate_false);
  check_noexcept(__cxa_contract_violation_assert_observe_ex_noexcept, __cxa_ak_assert, __cxa_dm_evaluation_exception);

  // The universal entry points read the kind, semantic and mode from the
  // chain; observe returns.
  BasicBlock block = make_basic_block("file.cpp", "int f(int)", 42, 7, "x > 0");
  KindBlock kinds  = make_kind_block(__cxa_ak_assert, __cxa_es_observe, __cxa_dm_predicate_false, block.get());
  __cxa_contract_violation(kinds.data());
  assert(calls == 13 && last.kind == __cxa_ak_assert && last.semantic == __cxa_es_observe);
  __cxa_contract_violation_noexcept(kinds.data());
  assert(calls == 14 && std::strcmp(last.comment, "x > 0") == 0);

  // Stripped call site passing nullptr chain head to a specialized entry point.
  __cxa_contract_violation_pre_observe_pf(nullptr);
  assert(calls == 15 && last.kind == __cxa_ak_pre && last.semantic == __cxa_es_observe &&
         std::strcmp(last.comment, "") == 0 && last.line == 0);

  // Null comment pointer yields "" (never nullptr).
  BasicBlock null_comment = make_basic_block("file.cpp", "f", 1, 1, nullptr);
  __cxa_contract_violation_assert_observe_pf(null_comment.data());
  assert(calls == 16 && std::strcmp(last.comment, "") == 0);

  // Unknown future even extension semantic (>= 0x06) is non-terminating.
  KindBlock ext_obs = make_kind_block(__cxa_ak_pre, 0x08, __cxa_dm_predicate_false, block.get());
  __cxa_contract_violation(ext_obs.data());
  assert(calls == 17 && last.semantic == 0x08);
  return 0;
}
