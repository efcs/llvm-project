//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// The C++ interface of [support.contract] to the contract-violation runtime of
// the Itanium C++ Contracts ABI.  The accessors of
// std::contracts::contract_violation read the chain of data blocks inline
// (<contracts>); what is here calls down into the runtime: the entry points,
// the dispatch to the handler and the default handler, which libc++abi
// provides when libc++ is built on it, and libc++ otherwise (see the end of
// this file).

#include <__config>
#include <__contracts/abi.h>
#include <contracts>

using namespace std::contracts;
using namespace __cxxabiv1;

void std::contracts::invoke_default_contract_violation_handler(const contract_violation& violation) noexcept {
  __contract_invoke_default_handler(&violation);
}

// When libc++ is not built on libc++abi, nothing else provides the runtime, so
// libc++ hosts it, the same way it hosts operator new; the entry points are
// exported from libc++ instead of libc++abi.
#if !defined(LIBCXX_BUILDING_LIBCXXABI)
#  include "support/contracts_runtime.ipp"
#endif
