// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A function with preconditions (and contract assertions in its body) can
// perform a tail call: they are checked before the call, and the callee's
// own contracts are checked by the callee.  (A postcondition cannot be
// combined with musttail; musttail-postcondition.cpp.)

bool check(int);
int callee(int x) pre(check(x)) post(r : check(r));

// CHECK-LABEL: define {{.*}} @_Z3prei(
// CHECK: call {{.*}} @_Z5checki(
// CHECK: call {{.*}} @_Z5checki(
// CHECK: musttail call noundef i32 @_Z6calleei(
// CHECK-NEXT: ret i32
int pre(int x) pre(check(x)) {
  contract_assert(check(x));
  [[clang::musttail]] return callee(x);
}
