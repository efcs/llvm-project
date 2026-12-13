// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu -fcontract-evaluation-semantic=ignore \
// RUN:   %t/M.cppm -emit-module-interface -o %t/M.ignore.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu -fcontract-evaluation-semantic=enforce \
// RUN:   %t/M.cppm -emit-module-interface -o %t/M.enforce.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu -fcontract-evaluation-semantic=enforce \
// RUN:   -fmodule-file=M=%t/M.ignore.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp --check-prefixes=CHECK,ENFORCE
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu -fcontract-evaluation-semantic=observe \
// RUN:   -fmodule-file=M=%t/M.enforce.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp --check-prefixes=CHECK,OBSERVE
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu -fcontract-evaluation-semantic=quick_enforce \
// RUN:   -fmodule-file=M=%t/M.ignore.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp --check-prefixes=CHECK,QUICK
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu -fcontract-evaluation-semantic=ignore \
// RUN:   -fmodule-file=M=%t/M.enforce.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp --check-prefix=IGNORE

// The evaluation semantic of a contract assertion is chosen by the
// translation unit that generates code for it, not by the module interface
// it was read from: a module built with the ignore semantic has its
// contracts checked by an importer that enforces, observes or quick-enforces
// them, and one built with enforce is ignored by an importer that ignores
// them.  The semantic is not part of the module file.

//--- M.cppm
export module M;
export inline int f(const int x) pre(x > 0) post(r : r == x) {
  contract_assert(x != 3);
  return x;
}
export template <class T> T t(const T x) pre(x > 0) { return x; }

//--- Use.cpp
import M;
int use(int v) { return f(v) + t(v); }

// CHECK-LABEL: define linkonce_odr noundef i32 @_ZW1M1fi(
// ENFORCE: call void @__cxa_contract_violation_pre_enforce_pf_noexcept(
// ENFORCE-NEXT: unreachable
// ENFORCE: call void @__cxa_contract_violation_post_enforce_pf_noexcept(
// ENFORCE: call void @__cxa_contract_violation_assert_enforce_pf_noexcept(
// OBSERVE: call void @__cxa_contract_violation_pre_observe_pf_noexcept(
// OBSERVE-NEXT: br label %contract.end
// OBSERVE: call void @__cxa_contract_violation_assert_observe_pf_noexcept(
// OBSERVE: call void @__cxa_contract_violation_post_observe_pf_noexcept(
// QUICK: contract.violation.trap.handler:
// QUICK-NEXT: call void @llvm.trap()
// CHECK-LABEL: define linkonce_odr noundef i32 @_ZW1M1tIiET_S1_(
// ENFORCE: call void @__cxa_contract_violation_pre_enforce_pf_noexcept(
// OBSERVE: call void @__cxa_contract_violation_pre_observe_pf_noexcept(
// QUICK: call void @llvm.trap()

// IGNORE-NOT: __cxa_contract_violation
// IGNORE-NOT: @llvm.trap
