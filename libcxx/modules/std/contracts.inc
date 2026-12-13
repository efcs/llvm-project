// -*- C++ -*-
//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

export namespace std::contracts {
  using std::contracts::assertion_kind;
  using std::contracts::contract_violation;
  using std::contracts::detection_mode;
  using std::contracts::evaluation_semantic;
  using std::contracts::invoke_default_contract_violation_handler;
} // namespace std::contracts

// P4451: the enforced label, under the same condition <contracts> declares it.
#if defined(__clang_contracts_p4451) || (!defined(__clang__) && defined(__cpp_contracts) && __cpp_contracts >= 202611L)
export namespace std::contracts::controls {
  using std::contracts::controls::enforced;
} // namespace std::contracts::controls
#endif
