//===- ContractOptions.h - C++ Contract Options -----------------*- C++ -*-===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
/// \file
/// Defines common enums and types used by contracts and contract attributes.
//
//===----------------------------------------------------------------------===//

#ifndef LLVM_CLANG_BASIC_CONTRACT_OPTIONS_H
#define LLVM_CLANG_BASIC_CONTRACT_OPTIONS_H

#include "llvm/ADT/StringRef.h"
#include <cstdint>

namespace clang {

/// The kind of contract, as classified internally by the implementation.
///
/// NOTE: This is deliberately distinct from ContractAssertionKind (the
/// ABI-visible std::contracts::assertion_kind). Do not cast between them.
enum class ContractKind {
  /// A function precondition
  Pre,

  /// A function postcondition
  Post,

  /// contract_assert
  Assert,
};

/// Width of the packed ContractKind field in a serialized ContractStmt.
inline constexpr unsigned NumContractKindBits = 2;
static_assert(static_cast<unsigned>(ContractKind::Assert) <
                  (1u << NumContractKindBits),
              "NumContractKindBits is too narrow for ContractKind");

/// std::contracts::assertion_kind, as a violation reports it.
enum class ContractAssertionKind {
  Pre = 1,
  Post = 2,
  Assert = 3,
};

/// Contract evaluation mode. Determines whether to check contracts, and
/// whether contract failures cause compile errors.
///
/// Values match std::contracts::evaluation_semantic per
/// [support.contract.enum].
enum class ContractEvaluationSemantic {
  Ignore = 1,
  Observe = 2,
  Enforce = 3,
  QuickEnforce = 4,
  /// Not a semantic: one past the last one.
  End
};

/// The first and last ContractEvaluationSemantic values.
constexpr unsigned FirstContractEvaluationSemantic =
    static_cast<unsigned>(ContractEvaluationSemantic::Ignore);
constexpr unsigned LastContractEvaluationSemantic =
    static_cast<unsigned>(ContractEvaluationSemantic::End) - 1;

/// Whether an evaluation with semantic \p S evaluates no predicate at all.
constexpr bool isNonCheckingContractSemantic(ContractEvaluationSemantic S) {
  return S == ContractEvaluationSemantic::Ignore;
}

/// Whether an evaluation with semantic \p S checks the predicate and, on a
/// violation, calls the violation handler and then continues.
constexpr bool isObservingContractSemantic(ContractEvaluationSemantic S) {
  return S == ContractEvaluationSemantic::Observe;
}

/// Whether an evaluation with semantic \p S checks the predicate and, on a
/// violation, calls the violation handler and then terminates.
constexpr bool isEnforcingContractSemantic(ContractEvaluationSemantic S) {
  return S == ContractEvaluationSemantic::Enforce;
}

/// Parse a contract evaluation semantic name (e.g. "observe",
/// "quick_enforce") to its enum value. Returns false if Name does not name a
/// known semantic.
inline bool contractSemanticFromName(llvm::StringRef Name,
                                     ContractEvaluationSemantic &Out) {
  if (Name == "ignore")
    Out = ContractEvaluationSemantic::Ignore;
  else if (Name == "observe")
    Out = ContractEvaluationSemantic::Observe;
  else if (Name == "enforce")
    Out = ContractEvaluationSemantic::Enforce;
  else if (Name == "quick_enforce")
    Out = ContractEvaluationSemantic::QuickEnforce;
  else
    return false;
  return true;
}

/// The canonical spelling for a contract evaluation semantic value; the
/// inverse of contractSemanticFromName.
inline llvm::StringRef
contractSemanticName(ContractEvaluationSemantic Semantic) {
  switch (Semantic) {
  case ContractEvaluationSemantic::Ignore:
    return "ignore";
  case ContractEvaluationSemantic::Observe:
    return "observe";
  case ContractEvaluationSemantic::Enforce:
    return "enforce";
  case ContractEvaluationSemantic::QuickEnforce:
    return "quick_enforce";
  case ContractEvaluationSemantic::End:
    break;
  }
  return "invalid";
}

// Values match std::contracts::detection_mode per [support.contract.enum].
enum class ContractDetectionMode {
  PredicateFailed = 1,
  ExceptionRaised = 2
};

/// Indicates whether the contract-scope information was pushed before the
/// function's declaration context was available (and so needs special handling
/// when adjusting the context).
enum class ContractScopeOffset { ParentContext, FunctionContext };

/// The contract options for a translation unit.
class ContractOptions {
public:
  ContractOptions() = default;

  /// The evaluation semantic of the translation unit: set by
  /// -fcontract-evaluation-semantic= (marshalled).
  ContractEvaluationSemantic DefaultSemantic =
      ContractEvaluationSemantic::Enforce;
};

} // namespace clang

#endif // LLVM_CLANG_BASIC_CONTRACT_OPTIONS_H
