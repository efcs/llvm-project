// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-unknown-linux-gnu -emit-llvm -o - %s | FileCheck %s

// The postconditions of a function whose parameter the callee destroys (a
// [[clang::trivial_abi]] class on the Itanium ABI) are evaluated before that
// parameter's destructor runs ([expr.call]), on the early return
// as on the last.  Runnable/post-callee-destroyed-param-run.cpp runs it.

struct [[clang::trivial_abi]] P {
  int v;
  P();
  P(const P &);
  ~P();
};
bool alive(const P &);

void f(const P p) post(alive(p)) {}
// CHECK-LABEL: define {{.*}}void @_Z1f1P(
// CHECK: call {{.*}}i1 @_Z5aliveRK1P(
// CHECK: call void @_ZN1PD1Ev(
// CHECK: ret void

int g(const P p, bool early) post(r : r > 0 && alive(p)) {
  if (early)
    return 1;
  return p.v;
}
// CHECK-LABEL: define {{.*}}i32 @_Z1g1Pb(
// CHECK: call {{.*}}i1 @_Z5aliveRK1P(
// CHECK: call void @_ZN1PD1Ev(
// CHECK: ret i32
