//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17
// XFAIL: target={{.*}}-windows{{.*}}

// Safety invariants for libc++'s <contracts> and <source_location> integration:
//  - source_location::file_name() / function_name() never return nullptr even
//    when a stripped __cxa_source_location carries null pointers
//  - contract_violation::comment() and location() read unaligned payloads
//    safely and reject misaligned __cxa_source_location pointers

#include <cassert>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <contracts>
#include <source_location>

using namespace __cxxabiv1;
using namespace std::contracts;

template <std::size_t N>
struct alignas(__cxa_descriptor_data_t) TestDescriptor {
  std::uint8_t header;
  std::uint8_t num_entries;
  std::uint8_t field_ids[N];
  __cxa_descriptor_data_t data[N];

  const __cxa_descriptor_table_t* get() const {
    return reinterpret_cast<const __cxa_descriptor_table_t*>(this);
  }
};

struct __attribute__((packed)) UnalignedViolationBlock {
  const __cxa_descriptor_table_t* descriptor;
  const __cxa_contract_data_block* next;
  std::uint8_t pad;
  __cxa_source_location loc;
  std::int32_t comment_rel32;
};

struct AlignedNullStringsBlock {
  const __cxa_descriptor_table_t* descriptor;
  const __cxa_contract_data_block* next;
  __cxa_source_location loc;
  const char* comment;
};

static int seen_calls            = 0;
static const char* seen_comment  = nullptr;
static const char* seen_file     = nullptr;
static const char* seen_function = nullptr;
static std::uint_least32_t seen_line = 0;

extern "C" _LIBCPP_VISIBILITY("default") void __handle_contract_violation(const void* cv_ptr) {
  const auto& v = *static_cast<const contract_violation*>(cv_ptr);
  ++seen_calls;
  seen_comment  = v.comment();
  auto loc      = v.location();
  seen_file     = loc.file_name();
  seen_function = loc.function_name();
  seen_line     = loc.line();
}

int main(int, char**) {
  // 1. Null file_name / function_name in __cxa_source_location yield "" (never nullptr).
  TestDescriptor<2> aligned_desc = {
      (1u << 4) | __cxa_vendor_clang,
      2,
      {__cxa_field_source_location, __cxa_field_comment},
      {{offsetof(AlignedNullStringsBlock, loc)}, {offsetof(AlignedNullStringsBlock, comment)}},
  };
  AlignedNullStringsBlock null_str_blk = {aligned_desc.get(), nullptr, {nullptr, nullptr, 55, 9}, nullptr};
  __cxa_contract_violation_pre_observe_pf(&null_str_blk);
  assert(seen_calls == 1);
  assert(seen_comment != nullptr && std::strcmp(seen_comment, "") == 0);
  assert(seen_file != nullptr && std::strcmp(seen_file, "") == 0);
  assert(seen_function != nullptr && std::strcmp(seen_function, "") == 0);
  assert(seen_line == 55);

  // 2. Unaligned comment_rel32 is read safely; misaligned source_location is rejected cleanly.
  TestDescriptor<2> unaligned_desc = {
      (1u << 4) | __cxa_vendor_clang,
      2,
      {__cxa_field_source_location, __cxa_field_comment_rel32},
      {{offsetof(UnalignedViolationBlock, loc)}, {offsetof(UnalignedViolationBlock, comment_rel32)}},
  };
  struct Bundle {
    UnalignedViolationBlock blk;
    char text[16];
  } b{};
  std::strcpy(b.text, "rel32_unaligned");
  b.blk.descriptor    = unaligned_desc.get();
  b.blk.next          = nullptr;
  b.blk.loc           = {"bad.cpp", "bad", 99, 1};
  b.blk.comment_rel32 = static_cast<std::int32_t>(b.text - reinterpret_cast<char*>(&b.blk.comment_rel32));

  __cxa_contract_violation_assert_observe_pf(&b.blk);
  assert(seen_calls == 2);
  assert(seen_comment != nullptr && std::strcmp(seen_comment, "rel32_unaligned") == 0);
  // Misaligned __cxa_source_location falls back safely to default source_location{}.
  assert(seen_file != nullptr && std::strcmp(seen_file, "") == 0);
  assert(seen_function != nullptr && std::strcmp(seen_function, "") == 0);
  assert(seen_line == 0);

  return 0;
}
