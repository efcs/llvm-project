//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17

// Exercises __cxa_find_field and __cxa_find_vendor_field:
//  - first-block-wins and ids[] preference order with matched_id
//  - descriptor == nullptr skipped; table_version == 0 / 0xF stop walk
//  - v2 terminal static blocks (no `next` word) and bit-0 relative descriptors
//  - standard descriptor-level direct pointer (>= 0x80)
//  - vendor-scoped per-block offset (0x40..0x7F) isolation across vendors

#include <cassert>
#include <cstdint>
#include <cstring>

#include "support.h"

using namespace __cxxabiv1;

struct ExtendedBlock {
  const __cxa_descriptor_table_t* descriptor;
  const __cxa_contract_data_block* next;
};

int main(int, char**) {
  BasicBlock tail = make_basic_block("tail.cpp", "g", 2, 3, "tail");
  KindBlock kinds = make_kind_block(__cxa_ak_post, __cxa_es_observe, __cxa_dm_predicate_false, tail.get());
  BasicBlock head = make_basic_block("head.cpp", "f", 1, 2, "head", kinds.get());

  // The first block with the field provides it.
  const char* const* comment = __cxa_find_field_ptr<const char*>(head.get(), __cxa_field_comment);
  assert(comment && std::strcmp(*comment, "head") == 0);
  assert(__cxa_find_field_value<std::uint8_t>(head.get(), __cxa_field_assertion_kind, 0) == __cxa_ak_post);

  // A field no block has.
  assert(__cxa_find_field_ptr<void>(head.get(), 0x3E) == nullptr);

  // Multi-ID lookup: outer loop is blocks (first-block-wins), reports matched_id.
  const std::uint8_t ids[] = {__cxa_field_assertion_kind, __cxa_field_comment};
  std::uint8_t matched     = 0;
  assert(__cxa_find_field(head.get(), ids, 2, &matched) == &head.comment);
  assert(matched == __cxa_field_comment);

  // A block without a descriptor is skipped.
  ExtendedBlock skipped = {nullptr, tail.get()};
  const char* const* tail_comment =
      __cxa_find_field_ptr<const char*>(reinterpret_cast<const __cxa_contract_data_block*>(&skipped),
                                        __cxa_field_comment);
  assert(tail_comment && std::strcmp(*tail_comment, "tail") == 0);

  // table_version == 0 and 0xF stop walking safely without dereferencing poison next.
  DescriptorTable<1> v0_desc = {(0u << 4) | __cxa_vendor_generic, 1, {__cxa_field_comment}, {{sizeof(void*)}}};
  DescriptorTable<1> vf_desc = {(0xFu << 4) | __cxa_vendor_generic, 1, {__cxa_field_comment}, {{sizeof(void*)}}};
  struct PoisonBlock {
    const __cxa_descriptor_table_t* desc;
    std::uintptr_t poison_not_next;
  };
  PoisonBlock v0_blk = {v0_desc.get(), 0xDEAD0000DEAD0000ULL};
  PoisonBlock vf_blk = {vf_desc.get(), 0xDEAD0000DEAD0000ULL};
  assert(__cxa_find_field_ptr<void>(reinterpret_cast<const __cxa_contract_data_block*>(&v0_blk), __cxa_field_comment) ==
         nullptr);
  assert(__cxa_find_field_ptr<void>(reinterpret_cast<const __cxa_contract_data_block*>(&vf_blk), __cxa_field_comment) ==
         nullptr);

  // Standard descriptor-level direct-pointer field (>= 0x80, bit 6 == 0).
  static const int payload               = 42;
  DescriptorTable<1> extended_descriptor = {kClangHeader, 1, {0x80}, {{0}}};
  extended_descriptor.data[0].__pointer_ = &payload;
  ExtendedBlock extended                 = {extended_descriptor.get(), nullptr};
  assert(__cxa_find_field_ptr<int>(reinterpret_cast<const __cxa_contract_data_block*>(&extended), 0x80) == &payload);

  // V2 terminal block (no next word) + bit-0 relative descriptor (positive & negative).
  struct V2Block {
    std::uintptr_t descriptor_raw;
    std::int32_t comment_rel32;
  };
  struct Bundle {
    V2Block before;
    DescriptorTable<1> desc;
    V2Block after;
    char text[12];
  } bundle    = {};
  bundle.desc = {kClangV2Header, 1, {__cxa_field_comment_rel32}, {{offsetof(V2Block, comment_rel32)}}};
  std::strcpy(bundle.text, "compact_v2");
  auto pos_delta = reinterpret_cast<std::intptr_t>(&bundle.desc) - reinterpret_cast<std::intptr_t>(&bundle.before);
  auto neg_delta = reinterpret_cast<std::intptr_t>(&bundle.desc) - reinterpret_cast<std::intptr_t>(&bundle.after);
  bundle.before.descriptor_raw = static_cast<std::uintptr_t>(pos_delta) | std::uintptr_t(1);
  bundle.after.descriptor_raw  = static_cast<std::uintptr_t>(neg_delta) | std::uintptr_t(1);
  bundle.before.comment_rel32  = static_cast<std::int32_t>(bundle.text - reinterpret_cast<char*>(&bundle.before.comment_rel32));
  bundle.after.comment_rel32   = static_cast<std::int32_t>(bundle.text - reinterpret_cast<char*>(&bundle.after.comment_rel32));

  const auto* p1 = __cxa_find_field_ptr<std::int32_t>(
      reinterpret_cast<const __cxa_contract_data_block*>(&bundle.before), __cxa_field_comment_rel32);
  const auto* p2 = __cxa_find_field_ptr<std::int32_t>(
      reinterpret_cast<const __cxa_contract_data_block*>(&bundle.after), __cxa_field_comment_rel32);
  assert(p1 && std::strcmp(reinterpret_cast<const char*>(p1) + *p1, "compact_v2") == 0);
  assert(p2 && std::strcmp(reinterpret_cast<const char*>(p2) + *p2, "compact_v2") == 0);
  // Missing field on v2 terminal block stops without reading past struct.
  assert(__cxa_find_field_ptr<void>(
             reinterpret_cast<const __cxa_contract_data_block*>(&bundle.before), __cxa_field_assertion_kind) ==
         nullptr);

  // Vendor-scoped per-block offset (0x40) isolation across GCC and Clang blocks.
  constexpr std::uint8_t kVendorField = 0x40;
  struct VendorBlock {
    const __cxa_descriptor_table_t* descriptor;
    const __cxa_contract_data_block* next;
    std::uint32_t value;
  };
  DescriptorTable<1> gcc_desc   = {(1u << 4) | __cxa_vendor_gcc, 1, {kVendorField}, {{offsetof(VendorBlock, value)}}};
  DescriptorTable<1> clang_desc = {(2u << 4) | __cxa_vendor_clang, 1, {kVendorField}, {{offsetof(VendorBlock, value)}}};
  VendorBlock clang_blk         = {clang_desc.get(), nullptr, 0xCAFEBABEu};
  VendorBlock gcc_blk           = {gcc_desc.get(), reinterpret_cast<const __cxa_contract_data_block*>(&clang_blk), 0xDEADBEEFu};
  const auto* vchain            = reinterpret_cast<const __cxa_contract_data_block*>(&gcc_blk);

  matched = 0xFF;
  assert(__cxa_find_field(vchain, &kVendorField, 1, &matched) == nullptr && matched == 0);
  const void* pc = __cxa_find_vendor_field(vchain, __cxa_vendor_clang, &kVendorField, 1, &matched);
  assert(pc && *static_cast<const std::uint32_t*>(pc) == 0xCAFEBABEu && matched == kVendorField);
  const void* pg = __cxa_find_vendor_field(vchain, __cxa_vendor_gcc, &kVendorField, 1, &matched);
  assert(pg && *static_cast<const std::uint32_t*>(pg) == 0xDEADBEEFu && matched == kVendorField);

  // An empty chain.
  assert(__cxa_find_field_ptr<void>(nullptr, __cxa_field_comment) == nullptr);
  return 0;
}
