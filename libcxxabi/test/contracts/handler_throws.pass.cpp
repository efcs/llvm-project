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

// A handler that exits via an exception at an entry point that is not
// _noexcept propagates the exception to the caller, for observe and enforce
// alike (enforce terminates only when the handler returns).

#include <cassert>

#include "support.h"

using namespace __cxxabiv1;

int calls = 0;

CONTRACTS_TEST_HANDLER() {
  ++calls;
  throw calls;
}

template <class F>
int caught(F entry) {
  BasicBlock block = make_basic_block("file.cpp", "f", 1, 1, "x > 0");
  try {
    entry(block.data());
  } catch (int i) {
    return i;
  }
  return 0;
}

int main(int, char**) {
  assert(caught(__cxa_contract_violation_pre_observe_pf) == 1);
  assert(caught(__cxa_contract_violation_post_enforce_pf) == 2);
  assert(caught(__cxa_contract_violation_assert_enforce_ex) == 3);
  assert(caught([](const void* data) {
           KindBlock kinds = make_kind_block(
               __cxa_ak_pre,
               __cxa_es_enforce,
               __cxa_dm_predicate_false,
               static_cast<const __cxa_contract_data_block*>(data));
           __cxa_contract_violation(kinds.data());
         }) == 4);
  return 0;
}
