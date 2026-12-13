//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17

// Without a replacement handler in the program, the default handler is used:
// it prints "file:line: kind(comment) failed" to stderr, leaving out the
// parts the violation does not have.  It can also be called directly, through
// __contract_invoke_default_handler.

#include <cassert>
#include <cstdio>
#include <string>

#include "support.h"

using namespace __cxxabiv1;

std::string read_file(const char* path) {
  std::FILE* f = std::fopen(path, "r");
  assert(f);
  std::string result;
  char buf[256];
  std::size_t n;
  while ((n = std::fread(buf, 1, sizeof(buf), f)) > 0)
    result.append(buf, n);
  std::fclose(f);
  return result;
}

int main(int, char**) {
  const char* path = "default_handler.stderr.txt";
  std::FILE* err   = std::freopen(path, "w", stderr);
  assert(err);

  BasicBlock block = make_basic_block("file.cpp", "int f(int)", 42, 7, "x > 0");
  __cxa_contract_violation_pre_observe_pf(block.data());
  __cxa_contract_violation_assert_observe_ex_noexcept(block.data());

  // No comment: the kind alone.  No file: the line alone.
  BasicBlock no_comment = make_basic_block("file.cpp", "int f(int)", 43, 7, "");
  BasicBlock no_file    = make_basic_block("", "", 44, 0, "x > 2");
  BasicBlock nothing    = make_basic_block("", "", 0, 0, "");
  __cxa_contract_violation_post_observe_pf(no_comment.data());
  __cxa_contract_violation_pre_observe_pf(no_file.data());
  __cxa_contract_violation_assert_observe_pf(nothing.data());

  // Called directly, with a chain that names no kind and evaluated nothing.
  KindBlock kinds = make_kind_block(__cxa_ak_unspecified, __cxa_es_enforce, __cxa_dm_unspecified);
  Violation v     = {kinds.get()};
  __contract_invoke_default_handler(&v);
  std::fflush(stderr);

  assert(read_file(path) == "file.cpp:42: pre(x > 0) failed\n"
                            "file.cpp:42: contract_assert(x > 0) exited via exception\n"
                            "file.cpp:43: post failed\n"
                            "line 44: pre(x > 2) failed\n"
                            "contract_assert failed\n"
                            "contract violation\n");
  return 0;
}
