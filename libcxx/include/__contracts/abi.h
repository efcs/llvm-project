//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#ifndef _LIBCPP___CONTRACTS_ABI_H
#define _LIBCPP___CONTRACTS_ABI_H

// The wire format of the Itanium C++ Contracts ABI.
//
// This header defines the binary interface between the code the compiler emits
// for a contract assertion and the contract-violation runtime: the data block
// chain that describes a violation, the descriptor tables that make the blocks
// self-describing, the enumerations encoded in them, and the entry points the
// compiler calls when a violation is detected.  The entry points are provided
// by the contract-violation runtime, libc++abi's (or libc++'s own when libc++
// is not built on libc++abi; see libcxx/src/support/contracts_runtime.ipp);
// std::contracts::contract_violation is a wrapper around the chain pointer
// that reads the data through __cxa_find_field.
//
// Every layout, enumerator value, and extern "C" symbol name here is ABI and
// must stay byte-compatible with the Itanium C++ Contracts ABI specification.

#include <__config>

#if !defined(_LIBCPP_HAS_NO_PRAGMA_SYSTEM_HEADER)
#  pragma GCC system_header
#endif

#ifndef _LIBCPP_CXX03_LANG

// The symbols of the contract-violation runtime are provided by the library
// that hosts it: libc++abi, or libc++ itself when it is built on another ABI
// library.  The host declares them with its export annotation, so that its
// definitions are exported; everywhere else they have default visibility and
// no dllimport annotation, since the host is not known.
#  if defined(_LIBCXXABI_BUILDING_LIBRARY)
#    define _LIBCPP_CONTRACTS_RUNTIME_VIS _LIBCXXABI_FUNC_VIS
#  elif defined(_LIBCPP_BUILDING_LIBRARY) && !defined(LIBCXX_BUILDING_LIBCXXABI)
#    define _LIBCPP_CONTRACTS_RUNTIME_VIS _LIBCPP_EXPORTED_FROM_ABI
#  elif defined(_LIBCPP_OBJECT_FORMAT_COFF)
#    define _LIBCPP_CONTRACTS_RUNTIME_VIS
#  else
#    define _LIBCPP_CONTRACTS_RUNTIME_VIS _LIBCPP_VISIBILITY("default")
#  endif

namespace __cxxabiv1 {

// The source location of an assertion.  Matches the layout of
// std::source_location::__impl in libc++ and libstdc++, enabling zero-copy
// construction of std::source_location.
#  if __has_attribute(__may_alias__)
struct __attribute__((__may_alias__)) __cxa_source_location {
#  else
struct __cxa_source_location {
#  endif
  const char* __file_name_;
  const char* __function_name_;
  __UINT32_TYPE__ __line_;
  __UINT32_TYPE__ __column_;
};

// The ABI wire encodings of std::contracts enumerations.  Each has fixed
// uint8_t width and fixed enumerator values, with 0x00 reserved for the
// unspecified / absent-field case.

enum __cxa_assertion_kind_t : __UINT8_TYPE__ {
  __cxa_ak_unspecified  = 0x00,
  __cxa_ak_pre          = 0x01,
  __cxa_ak_post         = 0x02,
  __cxa_ak_assert       = 0x03,
  __cxa_ak_manual       = 0x04,
  __cxa_ak_cassert      = 0x05,
  __cxa_ak_post_capture = 0x06,
  __cxa_ak_implicit     = 0x07,
};

enum __cxa_evaluation_semantic_t : __UINT8_TYPE__ {
  __cxa_es_unspecified      = 0x00,
  __cxa_es_ignore           = 0x01,
  __cxa_es_observe          = 0x02,
  __cxa_es_enforce          = 0x03,
  __cxa_es_quick_enforce    = 0x04,
  // 0x05 reserved
  __cxa_es_noexcept_observe = 0x06,
  __cxa_es_noexcept_enforce = 0x07,
};

// Forward-compatible termination classification: C++26 values 1..4 match 1:1,
// all extension semantics >= 0x06 encode termination in bit 0 (odd =
// terminating, even = non-terminating), and unspecified/reserved values
// (0x00, 0x05) fail closed so missing or unrecognized semantics terminate.
_LIBCPP_HIDE_FROM_ABI inline constexpr bool __cxa_semantic_is_terminating(__UINT8_TYPE__ __sem) noexcept {
  return __sem != __cxa_es_ignore && __sem != __cxa_es_observe && !(__sem >= 0x06 && (__sem & 0x01) == 0);
}

enum __cxa_detection_mode_t : __UINT8_TYPE__ {
  __cxa_dm_unspecified          = 0x00,
  __cxa_dm_predicate_false      = 0x01,
  __cxa_dm_evaluation_exception = 0x02,
};

// Field IDs.  Bit 7 (0x80) selects per-block byte offset (0) vs descriptor-
// level direct pointer (1).  Bit 6 (0x40) selects standard ABI ID (0) vs
// vendor-scoped ID (1).
enum __cxa_field_id_t : __UINT8_TYPE__ {
  __cxa_field_vendor_bit     = 0x40,
  __cxa_field_direct_ptr_bit = 0x80,

  // Standard per-block fields (0x01..0x3E): byte offset from block start.
  __cxa_field_source_location       = 0x01,
  __cxa_field_comment               = 0x02,
  __cxa_field_message               = 0x03,
  __cxa_field_local_handler         = 0x04,
  __cxa_field_query_function        = 0x05,
  __cxa_field_label_ptr             = 0x06,
  __cxa_field_assertion_kind        = 0x07,
  __cxa_field_evaluation_semantic   = 0x08,
  __cxa_field_detection_mode        = 0x09,
  // 0x0A reserved (unused in C++26 per P3819R0)
  __cxa_field_report                = 0x0B,
  __cxa_field_comment_rel32         = 0x0C,
  __cxa_field_message_rel32         = 0x0D,
  __cxa_field_source_location_ptr   = 0x0E,
  __cxa_field_source_location_rel32 = 0x0F,

  // Reserved escape sentinels.
  __cxa_field_std_offset_escape = 0x3F,
  __cxa_field_std_ptr_escape    = 0xBF,
};

// Function pointer types for P3400 local handler & query trampolines.
using __cxa_local_handler_fn_t _LIBCPP_NODEBUG = int (*)(const void*, const void*);
using __cxa_query_fn_t _LIBCPP_NODEBUG         = void* (*)(const void*, const void*, __SIZE_TYPE__);

// Vendor IDs (4 bits, low nibble of descriptor table header).
enum __cxa_vendor_id_t : __UINT8_TYPE__ {
  __cxa_vendor_generic = 0x0,
  __cxa_vendor_gcc     = 0x1,
  __cxa_vendor_clang   = 0x2,
  // 0x3..0xE reserved for additional Itanium ABI vendors
  __cxa_vendor_escape  = 0xF,
};

// Descriptor data entry.  For per-block fields ((id & 0x80) == 0), __offset_
// is a byte offset from the containing data block; for descriptor-level fields
// ((id & 0x80) != 0), __pointer_ points directly at shared data.
union __cxa_descriptor_data_t {
  __UINTPTR_TYPE__ __offset_;
  const void* __pointer_;
};

// Descriptor table: which fields a data block has and where to find them.
// Must be aligned to at least alignof(__cxa_descriptor_data_t).
//
// Binary layout:
//   byte 0:     [table_version : 4 bits][vendor_id : 4 bits]
//   byte 1:     num_entries
//   bytes 2..:  field_ids[num_entries]
//   <padding to alignof(__cxa_descriptor_data_t)>
//   data[num_entries] (__cxa_descriptor_data_t)
struct alignas(__cxa_descriptor_data_t) __cxa_descriptor_table_t {
  __UINT8_TYPE__ __header_;
  __UINT8_TYPE__ __num_entries_;
  __UINT8_TYPE__ __field_ids_[];

  _LIBCPP_HIDE_FROM_ABI __UINT8_TYPE__ __table_version() const noexcept { return __header_ >> 4; }

  _LIBCPP_HIDE_FROM_ABI __UINT8_TYPE__ __vendor_id() const noexcept { return __header_ & 0x0F; }

  _LIBCPP_HIDE_FROM_ABI const __cxa_descriptor_data_t* __data() const noexcept {
    constexpr __SIZE_TYPE__ __align = alignof(__cxa_descriptor_data_t);
    __SIZE_TYPE__ __off             = (2u + static_cast<__SIZE_TYPE__>(__num_entries_) + __align - 1u) & ~(__align - 1u);
    return reinterpret_cast<const __cxa_descriptor_data_t*>(reinterpret_cast<const __UINT8_TYPE__*>(this) + __off);
  }
};

// Data block: one node of the chain describing a violation.
// Word 0 holds either an absolute descriptor pointer (bit 0 == 0) or a signed
// two's-complement self-relative byte offset from the block to its descriptor
// (bit 0 == 1).  Odd table versions (1, 3, ..., 13) carry __next_ at word 1;
// even table versions (2, 4, ..., 14) are terminal static blocks with no
// __next_ word (fields start at offset sizeof(void*)).
struct __cxa_contract_data_block {
  __UINTPTR_TYPE__ __descriptor_raw_;
  const __cxa_contract_data_block* __next_;
};

_LIBCPP_HIDE_FROM_ABI inline const __cxa_descriptor_table_t*
__cxa_block_descriptor(const __cxa_contract_data_block* __block) noexcept {
  if (!__block)
    return nullptr;
  __UINTPTR_TYPE__ __raw = 0;
  __builtin_memcpy(&__raw, __block, sizeof(__raw));
  if (__raw == 0)
    return nullptr;
  __UINTPTR_TYPE__ __addr = 0;
  if (__raw & static_cast<__UINTPTR_TYPE__>(1)) {
    __INTPTR_TYPE__ __off = static_cast<__INTPTR_TYPE__>(__raw & ~static_cast<__UINTPTR_TYPE__>(1));
    if (__off == 0)
      return nullptr;
    __addr = reinterpret_cast<__UINTPTR_TYPE__>(__block) + static_cast<__UINTPTR_TYPE__>(__off);
  } else {
    __addr = __raw;
  }
  if (__addr == 0 || (__addr & (alignof(__cxa_descriptor_data_t) - 1u)) != 0)
    return nullptr;
  return reinterpret_cast<const __cxa_descriptor_table_t*>(__addr);
}

// Chain walking: walks the chain head to tail looking for standard field IDs
// ((id & 0x40) == 0), searching each block in ids[] preference order.  When
// __matched_id is non-null, writes the matched field ID (or 0 on miss).
extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS const void*
__cxa_find_field(const __cxa_contract_data_block* __chain,
                 const __UINT8_TYPE__* __ids,
                 __UINT8_TYPE__ __num_ids,
                 __UINT8_TYPE__* __matched_id = nullptr) noexcept;

// Vendor-scoped chain walking: restricts matches to blocks whose descriptor
// has __vendor_id() == __vendor_id and vendor field IDs ((id & 0x40) != 0).
extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS const void*
__cxa_find_vendor_field(const __cxa_contract_data_block* __chain,
                        __UINT8_TYPE__ __vendor_id,
                        const __UINT8_TYPE__* __ids,
                        __UINT8_TYPE__ __num_ids,
                        __UINT8_TYPE__* __matched_id = nullptr) noexcept;

// Typed convenience: the value of a scalar field.
template <typename _Tp>
_LIBCPP_HIDE_FROM_ABI _Tp __cxa_find_field_value(
    const __cxa_contract_data_block* __chain, __UINT8_TYPE__ __field_id, _Tp __default_value) noexcept {
  static_assert(__is_trivially_copyable(_Tp), "__cxa_find_field_value requires a trivially copyable type");
  const void* __p = __cxa_find_field(__chain, &__field_id, 1, nullptr);
  if (__p) {
    _Tp __val = __default_value;
    __builtin_memcpy(&__val, __p, sizeof(_Tp));
    return __val;
  }
  return __default_value;
}

// Typed convenience: the address of a structured field.
template <typename _Tp>
_LIBCPP_HIDE_FROM_ABI const _Tp*
__cxa_find_field_ptr(const __cxa_contract_data_block* __chain, __UINT8_TYPE__ __field_id) noexcept {
  return static_cast<const _Tp*>(__cxa_find_field(__chain, &__field_id, 1, nullptr));
}

} // namespace __cxxabiv1

// The entry points the compiler calls, and the default handler.  Each entry
// point takes the address of the head of a data block chain (or nullptr when
// all optional metadata is stripped).
extern "C" {

// The always-default contract-violation handler: prints a diagnostic for the
// contract_violation-layout object (pointer to the chain pointer) it receives.
_LIBCPP_CONTRACTS_RUNTIME_VIS void __contract_invoke_default_handler(const void* __violation) noexcept;

// Universal entry points: kind, semantic, and detection mode are read from
// the chain.
_LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation(const void* __data);
_LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_noexcept(const void* __data) noexcept;

// Specialized entry points: __cxa_contract_violation_<kind>_<semantic>_
// <mode>[_noexcept], where <mode> is pf (predicate_false) or ex
// (evaluation_exception), and _noexcept terminates when the handler exits via
// an exception.  The enforce variants do not return.
#  define _LIBCPP_CONTRACTS_ENTRY_POINTS(__kind)                                                                       \
    _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_observe_pf(const void*);                    \
    _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_observe_pf_noexcept(const void*) noexcept;  \
    _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_observe_ex(const void*);                    \
    _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_observe_ex_noexcept(const void*) noexcept;  \
    [[noreturn]] _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_enforce_pf(const void*);       \
    [[noreturn]] _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_enforce_pf_noexcept(           \
        const void*) noexcept;                                                                                         \
    [[noreturn]] _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_enforce_ex(const void*);       \
    [[noreturn]] _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##__kind##_enforce_ex_noexcept(           \
        const void*) noexcept;
_LIBCPP_CONTRACTS_ENTRY_POINTS(pre)
_LIBCPP_CONTRACTS_ENTRY_POINTS(post)
_LIBCPP_CONTRACTS_ENTRY_POINTS(assert)
#  undef _LIBCPP_CONTRACTS_ENTRY_POINTS
} // extern "C"

#endif // !_LIBCPP_CXX03_LANG

#endif // _LIBCPP___CONTRACTS_ABI_H
