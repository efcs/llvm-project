// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// Under the ignore semantic a contract assertion's predicate is not
// evaluated: no call to it, no check, no handler and no trap is emitted, and
// nothing is needed from <contracts> or a runtime.

bool predicate();

// CHECK-LABEL: define {{.*}} @_Z1fv(
// CHECK-NOT: call {{.*}}predicate
// CHECK-NOT: contract.violation
// CHECK-NOT: __cxa_contract_violation
// CHECK-NOT: llvm.trap
// CHECK: ret void
void f() pre(predicate()) { contract_assert(predicate()); }

// CHECK-LABEL: define {{.*}} @_Z1gv(
// CHECK-NOT: call {{.*}}predicate
// CHECK-NOT: contract.violation
// CHECK-NOT: __cxa_contract_violation
// CHECK-NOT: llvm.trap
// CHECK: ret i32 0
int g() post(predicate()) { return 0; }

// CHECK-NOT: __cxa_contract_violation
// CHECK-NOT: declare {{.*}}predicate
