//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17
// XFAIL: target={{.*}}-windows{{.*}}

// Safety invariants of the contract-violation runtime:
//  - null inputs to __cxa_block_descriptor, __cxa_find_field, and
//    __contract_invoke_default_handler
//  - corrupt/unaligned/self-zero descriptors stop walking without dereferencing
//    a possibly-absent next word
//  - reserved field IDs (0x00, 0x3F, 0xBF) and escape vendor ID (0xF) rejected
//  - corrupt per-block offsets overlapping the block header rejected
//  - cyclic chains terminate cleanly without hanging
//  - unaligned field payloads and stacked local handlers read safely

#include <cassert>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <string>

#include "support.h"

using namespace __cxxabiv1;

static int global_calls = 0;
static int local_calls  = 0;
static const void* seen_label = nullptr;

CONTRACTS_TEST_HANDLER() { ++global_calls; }

static int local_handler_passthrough(const void* label, const void*) {
  ++local_calls;
  seen_label = label;
  return 0;
}

static int local_handler_consume(const void* label, const void*) {
  ++local_calls;
  seen_label = label;
  return 1;
}

static std::string read_file(const char* path) {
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
  // 1. __cxa_block_descriptor rejects nullptr, self-relative 0 (raw == 1), and unaligned addresses.
  assert(__cxa_block_descriptor(nullptr) == nullptr);
  struct RawBlock {
    std::uintptr_t descriptor_raw;
    std::uintptr_t poison_not_next;
  };
  RawBlock self_zero = {1u, 0xDEAD0000DEAD0000ULL};
  RawBlock unaligned = {2u, 0xDEAD0000DEAD0000ULL};
  assert(__cxa_block_descriptor(reinterpret_cast<const __cxa_contract_data_block*>(&self_zero)) == nullptr);
  assert(__cxa_block_descriptor(reinterpret_cast<const __cxa_contract_data_block*>(&unaligned)) == nullptr);
  // Corrupt non-zero descriptors must stop chain walk without reading poison_not_next.
  assert(__cxa_find_field_ptr<void>(
             reinterpret_cast<const __cxa_contract_data_block*>(&self_zero), __cxa_field_comment) == nullptr);
  assert(__cxa_find_field_ptr<void>(
             reinterpret_cast<const __cxa_contract_data_block*>(&unaligned), __cxa_field_comment) == nullptr);

  // 2. Null ids / zero num_ids / reserved escape field IDs / escape vendor ID.
  BasicBlock basic = make_basic_block("a.cpp", "f", 10, 2, "x > 0");
  std::uint8_t matched = 0xAA;
  assert(__cxa_find_field(basic.get(), nullptr, 1, &matched) == nullptr && matched == 0);
  const std::uint8_t valid_id = __cxa_field_comment;
  matched                     = 0xAA;
  assert(__cxa_find_field(basic.get(), &valid_id, 0, &matched) == nullptr && matched == 0);

  const std::uint8_t reserved_ids[] = {0x00, __cxa_field_std_offset_escape, __cxa_field_std_ptr_escape};
  DescriptorTable<3> bad_id_desc    = {
      kClangHeader, 3, {0x00, __cxa_field_std_offset_escape, __cxa_field_std_ptr_escape},
      {{2 * sizeof(void*)}, {2 * sizeof(void*)}, {2 * sizeof(void*)}}};
  struct SimpleBlock {
    const __cxa_descriptor_table_t* descriptor;
    const __cxa_contract_data_block* next;
    std::uint64_t payload;
  };
  SimpleBlock bad_id_blk = {bad_id_desc.get(), nullptr, 123};
  matched                = 0xAA;
  assert(__cxa_find_field(reinterpret_cast<const __cxa_contract_data_block*>(&bad_id_blk), reserved_ids, 3, &matched) ==
         nullptr);
  assert(matched == 0);

  constexpr std::uint8_t kVendorField = 0x40;
  DescriptorTable<1> esc_vendor_desc  = {
      (1u << 4) | __cxa_vendor_escape, 1, {kVendorField}, {{offsetof(SimpleBlock, payload)}}};
  SimpleBlock esc_vendor_blk = {esc_vendor_desc.get(), nullptr, 456};
  matched                    = 0xAA;
  assert(__cxa_find_vendor_field(
             reinterpret_cast<const __cxa_contract_data_block*>(&esc_vendor_blk),
             __cxa_vendor_escape,
             &kVendorField,
             1,
             &matched) == nullptr &&
         matched == 0);

  // 3. Corrupt per-block offset overlapping descriptor_raw / next header is rejected.
  DescriptorTable<1> low_off_desc = {kClangHeader, 1, {__cxa_field_comment}, {{sizeof(void*)}}};
  SimpleBlock low_off_blk         = {low_off_desc.get(), nullptr, 0};
  assert(__cxa_find_field_ptr<void>(
             reinterpret_cast<const __cxa_contract_data_block*>(&low_off_blk), __cxa_field_comment) == nullptr);

  // 4. Cyclic chains (1-node self-loop, 2-node cycle, and null-descriptor self-loop) terminate safely.
  struct ChainNode {
    const __cxa_descriptor_table_t* descriptor;
    const __cxa_contract_data_block* next;
  };
  DescriptorTable<1> empty_desc = {kClangHeader, 0, {0}, {{0}}};
  ChainNode self_loop           = {empty_desc.get(), nullptr};
  self_loop.next                = reinterpret_cast<const __cxa_contract_data_block*>(&self_loop);
  assert(__cxa_find_field_ptr<void>(
             reinterpret_cast<const __cxa_contract_data_block*>(&self_loop), __cxa_field_comment) == nullptr);

  ChainNode node_a = {empty_desc.get(), nullptr};
  ChainNode node_b = {empty_desc.get(), reinterpret_cast<const __cxa_contract_data_block*>(&node_a)};
  node_a.next      = reinterpret_cast<const __cxa_contract_data_block*>(&node_b);
  assert(__cxa_find_field_ptr<void>(
             reinterpret_cast<const __cxa_contract_data_block*>(&node_a), __cxa_field_comment) == nullptr);

  ChainNode null_loop = {nullptr, nullptr};
  null_loop.next      = reinterpret_cast<const __cxa_contract_data_block*>(&null_loop);
  assert(__cxa_find_field_ptr<void>(
             reinterpret_cast<const __cxa_contract_data_block*>(&null_loop), __cxa_field_comment) == nullptr);

  // Dispatch on cyclic chain must not hang.
  int before_global = global_calls;
  __cxa_contract_violation_pre_observe_pf(&node_a);
  assert(global_calls == before_global + 1);

  // 5. Unaligned payloads (rel32, ptr, source_location, local_handler, label_ptr) and stacked local handlers.
  struct __attribute__((packed)) UnalignedBlock {
    const __cxa_descriptor_table_t* descriptor;
    const __cxa_contract_data_block* next;
    std::uint8_t pad;
    __cxa_local_handler_fn_t local_fn;
    const void* label;
    __cxa_source_location loc;
    std::int32_t comment_rel32;
  };
  static_assert(offsetof(UnalignedBlock, local_fn) % alignof(__cxa_local_handler_fn_t) == 1, "");
  static_assert(offsetof(UnalignedBlock, loc) % alignof(__cxa_source_location) == 1, "");

  DescriptorTable<4> unaligned_desc = {
      kClangHeader,
      4,
      {__cxa_field_local_handler, __cxa_field_label_ptr, __cxa_field_source_location, __cxa_field_comment_rel32},
      {{offsetof(UnalignedBlock, local_fn)},
       {offsetof(UnalignedBlock, label)},
       {offsetof(UnalignedBlock, loc)},
       {offsetof(UnalignedBlock, comment_rel32)}},
  };
  struct PackedBundle {
    UnalignedBlock b1;
    UnalignedBlock b2;
    char text[16];
  } pb{};
  std::strcpy(pb.text, "unaligned_ok");
  int tag1 = 1;
  int tag2 = 2;

  pb.b2.descriptor    = unaligned_desc.get();
  pb.b2.next          = nullptr;
  pb.b2.local_fn      = &local_handler_consume;
  pb.b2.label         = &tag2;
  pb.b2.loc           = {nullptr, nullptr, 77, 3};
  pb.b2.comment_rel32 = static_cast<std::int32_t>(pb.text - reinterpret_cast<char*>(&pb.b2.comment_rel32));

  pb.b1.descriptor    = unaligned_desc.get();
  pb.b1.next          = reinterpret_cast<const __cxa_contract_data_block*>(&pb.b2);
  pb.b1.local_fn      = &local_handler_passthrough;
  pb.b1.label         = &tag1;
  pb.b1.loc           = {"packed.cpp", "g", 88, 4};
  pb.b1.comment_rel32 = static_cast<std::int32_t>(pb.text - reinterpret_cast<char*>(&pb.b1.comment_rel32));

  before_global = global_calls;
  local_calls   = 0;
  __cxa_contract_violation_assert_observe_pf(&pb.b1);
  // Both stacked local handlers ran; b2 consumed the violation so global handler was skipped.
  assert(local_calls == 2);
  assert(seen_label == &tag2);
  assert(global_calls == before_global);

  // 6. __contract_invoke_default_handler handles nullptr violation and unaligned source_location / rel32.
  const char* path = "safety.stderr.txt";
  std::FILE* err   = std::freopen(path, "w", stderr);
  assert(err);
  __contract_invoke_default_handler(nullptr);
  Violation unaligned_v = {reinterpret_cast<const __cxa_contract_data_block*>(&pb.b1)};
  __contract_invoke_default_handler(&unaligned_v);
  std::fflush(stderr);
  assert(read_file(path) == "contract violation\n"
                            "packed.cpp:88: unaligned_ok\n");
  return 0;
}
