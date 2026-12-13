// -*- C++ -*-
//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// The contract-violation runtime of the Itanium C++ Contracts ABI.
//
// When a contract assertion is violated, the compiler calls one of the entry
// points below with the address of a chain of data blocks describing the
// violation (see <__contracts/abi.h>).  An entry point dispatches the
// violation to any per-assertion local handler, then to the program's
// replacement of ::handle_contract_violation if it has one, otherwise to the
// default handler.  If the evaluation semantic is terminating, the program is
// then terminated via std::abort().
//
// This file is compiled into the library that hosts the runtime:
//
//  * libc++abi, when libc++ is built on it (libcxxabi/src/cxa_contracts.cpp).
//    Keeping the dispatch and the default handler together there means
//    nothing here calls up into libc++, which matters for static linking and
//    for Mach-O's two-level namespace.
//
//  * libc++ itself, when it is built on another ABI library
//    (libcxx/src/contracts.cpp), as is done for operator new.
//
//===----------------------------------------------------------------------===//

#include <__config>
#include <__contracts/abi.h>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <exception>

using namespace __cxxabiv1;

//===----------------------------------------------------------------------===//
// Chain walking
//===----------------------------------------------------------------------===//

namespace {

inline const __cxa_contract_data_block*
read_next_block(const __cxa_contract_data_block* block) noexcept {
  const __cxa_contract_data_block* next = nullptr;
  std::memcpy(&next, reinterpret_cast<const uint8_t*>(block) + sizeof(uintptr_t), sizeof(next));
  return next;
}

inline const __cxa_contract_data_block*
next_block(const __cxa_contract_data_block* block, uint8_t table_version) noexcept {
  // Even table versions (2, 4, ..., 14) are terminal static blocks with no `next` word.
  if ((table_version & 1u) == 0)
    return nullptr;
  return read_next_block(block);
}

inline const void*
resolve_field_entry(const __cxa_contract_data_block* block, const __cxa_descriptor_table_t* desc, uint8_t idx) noexcept {
  const __cxa_descriptor_data_t* data = desc->__data();
  if ((desc->__field_ids_[idx] & __cxa_field_direct_ptr_bit) != 0)
    return data[idx].__pointer_;
  return reinterpret_cast<const char*>(block) + data[idx].__offset_;
}

const void* find_in_single_block(
    const __cxa_contract_data_block* block, const __cxa_descriptor_table_t* desc, uint8_t field_id) noexcept {
  for (uint8_t i = 0; i < desc->__num_entries_; ++i) {
    if (desc->__field_ids_[i] == field_id)
      return resolve_field_entry(block, desc, i);
  }
  return nullptr;
}

const void* find_field_impl(
    const __cxa_contract_data_block* chain,
    bool match_vendor,
    uint8_t vendor_id,
    const uint8_t* ids,
    uint8_t num_ids,
    uint8_t* matched_id) noexcept {
  for (const __cxa_contract_data_block* block = chain; block;) {
    const __cxa_descriptor_table_t* desc = __cxa_block_descriptor(block);
    if (!desc) {
      // A chained block with descriptor == nullptr contributes no fields and is skipped.
      block = read_next_block(block);
      continue;
    }
    uint8_t ver = desc->__table_version();
    if (ver == 0 || ver == 0x0F)
      break;

    if (!match_vendor || desc->__vendor_id() == vendor_id) {
      // Walk blocks head-to-tail (first-block-wins), checking ids[] in caller
      // preference order within each block.
      for (uint8_t j = 0; j < num_ids; ++j) {
        uint8_t want        = ids[j];
        bool is_vendor_flag = (want & __cxa_field_vendor_bit) != 0;
        if (is_vendor_flag != match_vendor)
          continue;
        for (uint8_t i = 0; i < desc->__num_entries_; ++i) {
          if (desc->__field_ids_[i] == want) {
            if (matched_id)
              *matched_id = want;
            return resolve_field_entry(block, desc, i);
          }
        }
      }
    }
    block = next_block(block, ver);
  }
  if (matched_id)
    *matched_id = 0;
  return nullptr;
}

} // namespace

extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS const void*
__cxa_find_field(const __cxa_contract_data_block* chain,
                 const uint8_t* ids,
                 uint8_t num_ids,
                 uint8_t* matched_id) noexcept {
  return find_field_impl(chain, /*match_vendor=*/false, 0, ids, num_ids, matched_id);
}

extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS const void*
__cxa_find_vendor_field(const __cxa_contract_data_block* chain,
                        uint8_t vendor_id,
                        const uint8_t* ids,
                        uint8_t num_ids,
                        uint8_t* matched_id) noexcept {
  return find_field_impl(chain, /*match_vendor=*/true, vendor_id, ids, num_ids, matched_id);
}

// The runtime's own helpers.
namespace {

const char* find_string(const __cxa_contract_data_block* chain, uint8_t rel32_id, uint8_t ptr_id) noexcept {
  uint8_t ids[2]  = {rel32_id, ptr_id};
  uint8_t matched = 0;
  const void* p   = __cxa_find_field(chain, ids, 2, &matched);
  if (!p)
    return nullptr;
  if (matched == rel32_id) {
    int32_t rel = *static_cast<const int32_t*>(p);
    return rel != 0 ? reinterpret_cast<const char*>(p) + rel : nullptr;
  }
  return *static_cast<const char* const*>(p);
}

const __cxa_source_location* find_location(const __cxa_contract_data_block* chain) noexcept {
  static constexpr uint8_t ids[3] = {
      __cxa_field_source_location_rel32,
      __cxa_field_source_location_ptr,
      __cxa_field_source_location,
  };
  uint8_t matched = 0;
  const void* p   = __cxa_find_field(chain, ids, 3, &matched);
  if (!p)
    return nullptr;
  if (matched == __cxa_field_source_location_rel32) {
    int32_t rel = *static_cast<const int32_t*>(p);
    return rel != 0 ? reinterpret_cast<const __cxa_source_location*>(reinterpret_cast<const uint8_t*>(p) + rel)
                    : nullptr;
  }
  if (matched == __cxa_field_source_location_ptr)
    return *static_cast<const __cxa_source_location* const*>(p);
  return static_cast<const __cxa_source_location*>(p);
}

// std::contracts::contract_violation holds nothing but the chain pointer, so
// this has the same layout and the handlers can be called with its address.
struct violation_t {
  const __cxa_contract_data_block* chain;
};

//===----------------------------------------------------------------------===//
// Override blocks
//===----------------------------------------------------------------------===//

// A specialized entry point knows the assertion kind, evaluation semantic and
// detection mode from its name.  It prepends an override block carrying these
// three fields to the caller's chain; first-block-wins resolution ensures they
// take precedence over anything in later blocks.
struct override_block_t {
  const __cxa_descriptor_table_t* descriptor;
  const __cxa_contract_data_block* next;
  uint8_t kind;
  uint8_t semantic;
  uint8_t mode;
};

struct alignas(__cxa_descriptor_data_t) override_descriptor_t {
  uint8_t header;
  uint8_t num_entries;
  uint8_t field_ids[3];
  __cxa_descriptor_data_t data[3];
};

static_assert(offsetof(override_descriptor_t, data) ==
                  ((2u + 3u + alignof(__cxa_descriptor_data_t) - 1u) & ~(alignof(__cxa_descriptor_data_t) - 1u)),
              "the override descriptor's data entries must match __cxa_descriptor_table_t::__data()");

constexpr override_descriptor_t override_descriptor = {
    (1u << 4) | __cxa_vendor_generic, // version 1 (chained)
    3,
    {__cxa_field_assertion_kind, __cxa_field_evaluation_semantic, __cxa_field_detection_mode},
    {{offsetof(override_block_t, kind)}, {offsetof(override_block_t, semantic)}, {offsetof(override_block_t, mode)}},
};

} // namespace

//===----------------------------------------------------------------------===//
// Handler resolution
//===----------------------------------------------------------------------===//

// The program's replacement of ::handle_contract_violation, if any, is reached
// through the C-linkage symbol __handle_contract_violation, emitted by the
// compiler for a qualifying global definition.
#if defined(_LIBCPP_OBJECT_FORMAT_MACHO)
// Mach-O's two-level namespace cannot express an undefined weak reference
// resolved by the main executable.  Instead, export a weak-coalesced default
// definition that a program's strong definition overrides (as for operator new).
extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS __attribute__((__weak__)) void
__handle_contract_violation(const void* violation) {
  __contract_invoke_default_handler(violation);
}
#elif defined(_LIBCPP_OBJECT_FORMAT_COFF)
// On COFF/Windows, a weak definition supports handler replacement within a
// single linked image (static linking); cross-DLL replacement falls back to
// this default definition.
extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS __attribute__((__weak__)) void
__handle_contract_violation(const void* violation) {
  __contract_invoke_default_handler(violation);
}
#else
extern "C" _LIBCPP_VISIBILITY("default") __attribute__((__weak__)) void
__handle_contract_violation(const void* violation);
#endif

// The dispatch.
namespace {

void call_handler(const violation_t& violation) {
#if defined(_LIBCPP_OBJECT_FORMAT_MACHO) || defined(_LIBCPP_OBJECT_FORMAT_COFF)
  __handle_contract_violation(&violation);
#else
  if (&__handle_contract_violation)
    __handle_contract_violation(&violation);
  else
    __contract_invoke_default_handler(&violation);
#endif
}

//===----------------------------------------------------------------------===//
// Dispatch
//===----------------------------------------------------------------------===//

// Dispatch a violation to any stacked per-assertion local handlers, then the
// global handler, and terminate via std::abort() if the semantic is
// terminating (including future odd extension semantics >= 0x06).
void dispatch(const __cxa_contract_data_block* chain, uint8_t semantic) {
  violation_t violation = {chain};

  bool handled_locally = false;
  for (const __cxa_contract_data_block* b = chain; b;) {
    const __cxa_descriptor_table_t* desc = __cxa_block_descriptor(b);
    if (!desc) {
      b = read_next_block(b);
      continue;
    }
    uint8_t ver = desc->__table_version();
    if (ver == 0 || ver == 0x0F)
      break;
    if (const void* fn_p = find_in_single_block(b, desc, __cxa_field_local_handler)) {
      auto local_fn = *static_cast<const __cxa_local_handler_fn_t*>(fn_p);
      if (local_fn) {
        const void* lbl_p = find_in_single_block(b, desc, __cxa_field_label_ptr);
        const void* label = lbl_p ? *static_cast<const void* const*>(lbl_p) : nullptr;
        if (local_fn(label, &violation) != 0) {
          handled_locally = true;
          break;
        }
      }
    }
    b = next_block(b, ver);
  }

  if (!handled_locally)
    call_handler(violation);

  if (__cxa_semantic_is_terminating(semantic))
    std::abort();
}

// Dispatch under the noexcept barrier: a handler that exits via an exception
// terminates the program, with the exception still active for the terminate
// handler to inspect.
void dispatch_noexcept(const __cxa_contract_data_block* chain, uint8_t semantic) noexcept {
#if _LIBCPP_HAS_EXCEPTIONS
  try {
    dispatch(chain, semantic);
  } catch (...) {
    std::terminate();
  }
#else
  dispatch(chain, semantic);
#endif
}

template <bool IsNoexcept>
void dispatch_with_override(const void* data, uint8_t kind, uint8_t semantic, uint8_t mode) {
  override_block_t block = {
      reinterpret_cast<const __cxa_descriptor_table_t*>(&override_descriptor),
      static_cast<const __cxa_contract_data_block*>(data),
      kind,
      semantic,
      mode,
  };
  const __cxa_contract_data_block* chain = reinterpret_cast<const __cxa_contract_data_block*>(&block);
  if (IsNoexcept)
    dispatch_noexcept(chain, semantic);
  else
    dispatch(chain, semantic);
}

// The semantic a universal entry point reads from the chain.  A quick_enforce
// violation never reaches the handler: it traps at once.
uint8_t universal_semantic(const __cxa_contract_data_block* chain) noexcept {
  uint8_t semantic = __cxa_find_field_value<uint8_t>(chain, __cxa_field_evaluation_semantic, __cxa_es_unspecified);
  if (semantic == __cxa_es_quick_enforce)
    __builtin_trap();
  return semantic;
}

//===----------------------------------------------------------------------===//
// The default handler
//===----------------------------------------------------------------------===//

const char* kind_name(uint8_t kind) noexcept {
  switch (kind) {
  case __cxa_ak_pre:
    return "pre";
  case __cxa_ak_post:
    return "post";
  case __cxa_ak_assert:
    return "contract_assert";
  case __cxa_ak_manual:
    return "manual";
  case __cxa_ak_cassert:
    return "assert";
  case __cxa_ak_post_capture:
    return "post_capture";
  case __cxa_ak_implicit:
    return "implicit";
  default:
    return nullptr;
  }
}

} // namespace

// The diagnostic is "file:line: kind(comment) failed", or "exited via
// exception" for a predicate whose evaluation exited via an exception.  Empty
// location or comment fields are omitted.
extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS void __contract_invoke_default_handler(const void* violation) noexcept {
  const __cxa_contract_data_block* chain = static_cast<const violation_t*>(violation)->chain;

  const char* file = "";
  uint32_t line    = 0;
  if (const __cxa_source_location* loc = find_location(chain)) {
    file = loc->__file_name_ ? loc->__file_name_ : "";
    line = loc->__line_;
  }
  if (*file)
    std::fprintf(stderr, "%s:%u: ", file, static_cast<unsigned>(line));
  else if (line != 0)
    std::fprintf(stderr, "line %u: ", static_cast<unsigned>(line));

  const char* kind =
      kind_name(__cxa_find_field_value<uint8_t>(chain, __cxa_field_assertion_kind, __cxa_ak_unspecified));
  const char* comment = find_string(chain, __cxa_field_comment_rel32, __cxa_field_comment);
  if (comment && *comment && kind)
    std::fprintf(stderr, "%s(%s)", kind, comment);
  else if (comment && *comment)
    std::fputs(comment, stderr);
  else if (kind)
    std::fputs(kind, stderr);
  else
    std::fputs("contract violation", stderr);

  switch (__cxa_find_field_value<uint8_t>(chain, __cxa_field_detection_mode, __cxa_dm_unspecified)) {
  case __cxa_dm_predicate_false:
    std::fputs(" failed", stderr);
    break;
  case __cxa_dm_evaluation_exception:
    std::fputs(" exited via exception", stderr);
    break;
  default:
    break;
  }
  if (const char* msg = find_string(chain, __cxa_field_message_rel32, __cxa_field_message)) {
    if (*msg)
      std::fprintf(stderr, ": %s", msg);
  }
  std::fputc('\n', stderr);
  std::fflush(stderr);
}

//===----------------------------------------------------------------------===//
// Entry points
//===----------------------------------------------------------------------===//

extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation(const void* data) {
  const __cxa_contract_data_block* chain = static_cast<const __cxa_contract_data_block*>(data);
  dispatch(chain, universal_semantic(chain));
}

extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_noexcept(const void* data) noexcept {
  const __cxa_contract_data_block* chain = static_cast<const __cxa_contract_data_block*>(data);
  dispatch_noexcept(chain, universal_semantic(chain));
}

#define CONTRACT_VIOLATION_OBSERVE_ENTRY_POINT(name, kind, semantic, mode)                                             \
  extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##name(const void* data) {                    \
    dispatch_with_override<false>(data, kind, semantic, mode);                                                         \
  }                                                                                                                    \
  extern "C" _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##name##_noexcept(const void* data)           \
      noexcept {                                                                                                       \
    dispatch_with_override<true>(data, kind, semantic, mode);                                                          \
  }

#define CONTRACT_VIOLATION_ENFORCE_ENTRY_POINT(name, kind, semantic, mode)                                             \
  extern "C" [[noreturn]] _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##name(const void* data) {       \
    dispatch_with_override<false>(data, kind, semantic, mode);                                                         \
    __builtin_trap();                                                                                                  \
  }                                                                                                                    \
  extern "C" [[noreturn]] _LIBCPP_CONTRACTS_RUNTIME_VIS void __cxa_contract_violation_##name##_noexcept(               \
      const void* data) noexcept {                                                                                     \
    dispatch_with_override<true>(data, kind, semantic, mode);                                                          \
    __builtin_trap();                                                                                                  \
  }

#define CONTRACT_VIOLATION_ENTRY_POINTS(name, kind)                                                                    \
  CONTRACT_VIOLATION_OBSERVE_ENTRY_POINT(name##_observe_pf, kind, __cxa_es_observe, __cxa_dm_predicate_false)          \
  CONTRACT_VIOLATION_OBSERVE_ENTRY_POINT(name##_observe_ex, kind, __cxa_es_observe, __cxa_dm_evaluation_exception)     \
  CONTRACT_VIOLATION_ENFORCE_ENTRY_POINT(name##_enforce_pf, kind, __cxa_es_enforce, __cxa_dm_predicate_false)          \
  CONTRACT_VIOLATION_ENFORCE_ENTRY_POINT(name##_enforce_ex, kind, __cxa_es_enforce, __cxa_dm_evaluation_exception)

CONTRACT_VIOLATION_ENTRY_POINTS(pre, __cxa_ak_pre)
CONTRACT_VIOLATION_ENTRY_POINTS(post, __cxa_ak_post)
CONTRACT_VIOLATION_ENTRY_POINTS(assert, __cxa_ak_assert)
