// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu \
// RUN:   -fcontract-evaluation-semantic=ignore \
// RUN:   %t/M.cppm -emit-module-interface -o %t/M.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu \
// RUN:   -fcontract-evaluation-semantic=ignore %t/M.pcm -emit-llvm -o - \
// RUN:   | FileCheck %s --check-prefix=IGNORE
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu \
// RUN:   -fcontract-evaluation-semantic=observe %t/M.pcm -emit-llvm -o - \
// RUN:   | FileCheck %s --check-prefix=OBSERVE
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu \
// RUN:   -fcontract-evaluation-semantic=quick_enforce %t/M.pcm -emit-llvm -o - \
// RUN:   | FileCheck %s --check-prefix=QUICK

// In the two-phase build of a named module, the module file is itself
// compiled to code in the second phase; the evaluation semantic of that
// command applies to the functions defined in the module, whatever the
// first phase was given: the semantic is a property of the
// translation unit that evaluates the assertion, not of the module file.

//--- M.cppm
export module M;
export int f(int x) pre(x > 0) { return x; }

// IGNORE-NOT: __cxa_contract_violation
// OBSERVE: __cxa_contract_violation_pre_observe
// QUICK-NOT: __cxa_contract_violation
// QUICK: llvm.trap
