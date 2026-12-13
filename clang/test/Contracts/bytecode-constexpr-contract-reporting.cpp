// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/constexpr-contract-every-violation.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/constexpr-contract-array-bound.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/constexpr-contract-observe-warning-once.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/contract-constexpr-side-effect-rollback.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify -fexperimental-new-constant-interpreter %S/constexpr-observe-nonconstant-predicate.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/constexpr-contract-observe-not-constant-init.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/matrix-notional-observe-warnings.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -Winvalid-constexpr -fsyntax-only -verify=common,checked -fexperimental-new-constant-interpreter %S/p2900-constexpr-potential-postcondition.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -Winvalid-constexpr -fsyntax-only -verify=common -fexperimental-new-constant-interpreter %S/p2900-constexpr-potential-postcondition.cpp

// The bytecode constant interpreter reports the contract violations of a
// constant evaluation as the tree evaluator does: a not-constant
// predicate is a violation reported once the
// evaluation completes, every violation is reported at its own assertion, an
// observe warning is issued once -- for a const local read again in a later
// evaluation too -- what a predicate modifies is undone, and a
// postcondition the body does not reach is still checked when deciding whether
// a function can be constant.  These are the tree evaluator's own tests, run
// under the interpreter; `bin/clang/test.sh --bytecode` (lit parameter
// contracts-bytecode) runs the whole directory that way.
