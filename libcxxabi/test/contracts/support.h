//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// Support for testing the contract-violation runtime of the Itanium C++
// Contracts ABI: data block chains built by hand, exactly as the specification
// lays them out, and a reader of the chain the handler is passed, so that the
// tests depend neither on the compiler's support for contracts nor on libc++'s
// std::contracts::contract_violation.

#ifndef LIBCXXABI_TEST_CONTRACTS_SUPPORT_H
#define LIBCXXABI_TEST_CONTRACTS_SUPPORT_H

#include <cstddef>
#include <cstdint>

#include <__contracts/abi.h>

// Independent check of the ABI wire constants against the specification.
static_assert(__cxxabiv1::__cxa_ak_unspecified == 0x00, "");
static_assert(__cxxabiv1::__cxa_ak_pre == 0x01, "");
static_assert(__cxxabiv1::__cxa_ak_post == 0x02, "");
static_assert(__cxxabiv1::__cxa_ak_assert == 0x03, "");
static_assert(__cxxabiv1::__cxa_es_unspecified == 0x00, "");
static_assert(__cxxabiv1::__cxa_es_ignore == 0x01, "");
static_assert(__cxxabiv1::__cxa_es_observe == 0x02, "");
static_assert(__cxxabiv1::__cxa_es_enforce == 0x03, "");
static_assert(__cxxabiv1::__cxa_es_quick_enforce == 0x04, "");
static_assert(__cxxabiv1::__cxa_es_noexcept_observe == 0x06, "");
static_assert(__cxxabiv1::__cxa_es_noexcept_enforce == 0x07, "");
static_assert(__cxxabiv1::__cxa_dm_unspecified == 0x00, "");
static_assert(__cxxabiv1::__cxa_dm_predicate_false == 0x01, "");
static_assert(__cxxabiv1::__cxa_dm_evaluation_exception == 0x02, "");
static_assert(__cxxabiv1::__cxa_field_source_location == 0x01, "");
static_assert(__cxxabiv1::__cxa_field_comment == 0x02, "");
static_assert(__cxxabiv1::__cxa_field_message == 0x03, "");
static_assert(__cxxabiv1::__cxa_field_local_handler == 0x04, "");
static_assert(__cxxabiv1::__cxa_field_query_function == 0x05, "");
static_assert(__cxxabiv1::__cxa_field_label_ptr == 0x06, "");
static_assert(__cxxabiv1::__cxa_field_assertion_kind == 0x07, "");
static_assert(__cxxabiv1::__cxa_field_evaluation_semantic == 0x08, "");
static_assert(__cxxabiv1::__cxa_field_detection_mode == 0x09, "");
static_assert(__cxxabiv1::__cxa_field_comment_rel32 == 0x0C, "");
static_assert(__cxxabiv1::__cxa_field_message_rel32 == 0x0D, "");
static_assert(__cxxabiv1::__cxa_field_source_location_ptr == 0x0E, "");
static_assert(__cxxabiv1::__cxa_field_source_location_rel32 == 0x0F, "");
static_assert(__cxxabiv1::__cxa_field_vendor_bit == 0x40, "");
static_assert(__cxxabiv1::__cxa_field_direct_ptr_bit == 0x80, "");
static_assert(__cxxabiv1::__cxa_vendor_generic == 0x0, "");
static_assert(__cxxabiv1::__cxa_vendor_clang == 0x2, "");

static_assert(__cxxabiv1::__cxa_semantic_is_terminating(__cxxabiv1::__cxa_es_unspecified), "");
static_assert(!__cxxabiv1::__cxa_semantic_is_terminating(__cxxabiv1::__cxa_es_ignore), "");
static_assert(__cxxabiv1::__cxa_semantic_is_terminating(__cxxabiv1::__cxa_es_enforce), "");
static_assert(__cxxabiv1::__cxa_semantic_is_terminating(__cxxabiv1::__cxa_es_quick_enforce), "");
static_assert(__cxxabiv1::__cxa_semantic_is_terminating(0x05), "");
static_assert(!__cxxabiv1::__cxa_semantic_is_terminating(__cxxabiv1::__cxa_es_observe), "");
static_assert(!__cxxabiv1::__cxa_semantic_is_terminating(__cxxabiv1::__cxa_es_noexcept_observe), "");
static_assert(__cxxabiv1::__cxa_semantic_is_terminating(__cxxabiv1::__cxa_es_noexcept_enforce), "");
static_assert(!__cxxabiv1::__cxa_semantic_is_terminating(0x08), "");
static_assert(__cxxabiv1::__cxa_semantic_is_terminating(0x09), "");

static_assert(sizeof(__cxxabiv1::__cxa_source_location) == 2 * sizeof(void*) + 2 * sizeof(std::uint32_t), "");
static_assert(sizeof(__cxxabiv1::__cxa_descriptor_data_t) == sizeof(void*), "");
static_assert(alignof(__cxxabiv1::__cxa_descriptor_table_t) >= alignof(__cxxabiv1::__cxa_descriptor_data_t), "");
static_assert(sizeof(__cxxabiv1::__cxa_contract_data_block) == 2 * sizeof(void*), "");
static_assert(offsetof(__cxxabiv1::__cxa_contract_data_block, __next_) == sizeof(void*), "");

// A descriptor table with N entries.  alignas(__cxa_descriptor_data_t) lets
// the compiler insert exact ABI padding without zero-length arrays on 32-bit.
template <std::size_t N>
struct alignas(__cxxabiv1::__cxa_descriptor_data_t) DescriptorTable {
  std::uint8_t header;
  std::uint8_t num_entries;
  std::uint8_t field_ids[N];
  __cxxabiv1::__cxa_descriptor_data_t data[N];

  const __cxxabiv1::__cxa_descriptor_table_t* get() const {
    return reinterpret_cast<const __cxxabiv1::__cxa_descriptor_table_t*>(this);
  }
};

constexpr std::uint8_t kGenericHeader = (1u << 4) | __cxxabiv1::__cxa_vendor_generic;
constexpr std::uint8_t kClangHeader   = (1u << 4) | __cxxabiv1::__cxa_vendor_clang;
constexpr std::uint8_t kClangV2Header = (2u << 4) | __cxxabiv1::__cxa_vendor_clang;

// The data block the compiler emits: the source location and the comment.
struct BasicBlock {
  const __cxxabiv1::__cxa_descriptor_table_t* descriptor;
  const __cxxabiv1::__cxa_contract_data_block* next;
  __cxxabiv1::__cxa_source_location location;
  const char* comment;

  const __cxxabiv1::__cxa_contract_data_block* get() const {
    return reinterpret_cast<const __cxxabiv1::__cxa_contract_data_block*>(this);
  }
  const void* data() const { return this; }
};

inline const DescriptorTable<2> basic_descriptor = {
    kClangHeader,
    2,
    {__cxxabiv1::__cxa_field_source_location, __cxxabiv1::__cxa_field_comment},
    {{offsetof(BasicBlock, location)}, {offsetof(BasicBlock, comment)}},
};

inline BasicBlock make_basic_block(
    const char* file,
    const char* function,
    std::uint32_t line,
    std::uint32_t column,
    const char* comment,
    const __cxxabiv1::__cxa_contract_data_block* next = nullptr) {
  return BasicBlock{basic_descriptor.get(), next, {file, function, line, column}, comment};
}

// A block with the kind, semantic and detection mode fields.
struct KindBlock {
  const __cxxabiv1::__cxa_descriptor_table_t* descriptor;
  const __cxxabiv1::__cxa_contract_data_block* next;
  std::uint8_t kind;
  std::uint8_t semantic;
  std::uint8_t mode;

  const __cxxabiv1::__cxa_contract_data_block* get() const {
    return reinterpret_cast<const __cxxabiv1::__cxa_contract_data_block*>(this);
  }
  const void* data() const { return this; }
};

inline const DescriptorTable<3> kind_descriptor = {
    kGenericHeader,
    3,
    {__cxxabiv1::__cxa_field_assertion_kind,
     __cxxabiv1::__cxa_field_evaluation_semantic,
     __cxxabiv1::__cxa_field_detection_mode},
    {{offsetof(KindBlock, kind)}, {offsetof(KindBlock, semantic)}, {offsetof(KindBlock, mode)}},
};

inline KindBlock make_kind_block(
    std::uint8_t kind,
    std::uint8_t semantic,
    std::uint8_t mode,
    const __cxxabiv1::__cxa_contract_data_block* next = nullptr) {
  return KindBlock{kind_descriptor.get(), next, kind, semantic, mode};
}

// What the handler sees: the address of an object holding the chain pointer.
struct Violation {
  const __cxxabiv1::__cxa_contract_data_block* chain;

  std::uint8_t byte(std::uint8_t id) const { return __cxxabiv1::__cxa_find_field_value<std::uint8_t>(chain, id, 0); }
  std::uint8_t kind() const { return byte(__cxxabiv1::__cxa_field_assertion_kind); }
  std::uint8_t semantic() const { return byte(__cxxabiv1::__cxa_field_evaluation_semantic); }
  std::uint8_t mode() const { return byte(__cxxabiv1::__cxa_field_detection_mode); }
  const char* comment() const {
    const char* const* p =
        __cxxabiv1::__cxa_find_field_ptr<const char*>(chain, __cxxabiv1::__cxa_field_comment);
    return (p && *p) ? *p : "";
  }
  const __cxxabiv1::__cxa_source_location* location() const {
    return __cxxabiv1::__cxa_find_field_ptr<__cxxabiv1::__cxa_source_location>(
        chain, __cxxabiv1::__cxa_field_source_location);
  }
};

// The replacement handler is reached through the C-linkage symbol the compiler
// emits for ::handle_contract_violation.  Export with default visibility so
// interposition works even when tests are built with -fvisibility=hidden.
#define CONTRACTS_TEST_HANDLER()                                                                                       \
  extern "C" _LIBCPP_VISIBILITY("default") void __handle_contract_violation([[maybe_unused]] const void* violation_ptr)

#endif // LIBCXXABI_TEST_CONTRACTS_SUPPORT_H
