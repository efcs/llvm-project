// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-unknown-linux-gnu -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-unknown-linux-gnu -mconstructor-aliases -O1 -disable-llvm-passes -emit-llvm -o - %s | FileCheck %s

// The postconditions of a destructor of a class with virtual bases are
// evaluated after the virtual bases are destroyed ([expr.call]):
// the complete-object destructor (D1) runs the body and the checks itself
// instead of calling the base-object one (D2), which destroys no virtual
// base; D2 evaluates them after the members and non-virtual bases.  The
// preconditions come after the subobjects' cleanups are in place.  With no
// postcondition, D1 still calls D2.  Runnable/dtor-post-after-virtual-base-
// run.cpp runs it.

bool pre_ok();
bool post_ok();
void body();
struct V { ~V(); };
struct B { ~B(); };
struct M { ~M(); };

struct S : B, virtual V {
  M m;
  ~S() pre(pre_ok()) post(post_ok());
};
S::~S() { body(); }

// CHECK-LABEL: define {{.*}}void @_ZN1SD2Ev(
// CHECK: call {{.*}}i1 @_Z6pre_okv()
// CHECK: call void @_Z4bodyv()
// CHECK: call void @_ZN1MD1Ev(
// CHECK: call void @_ZN1BD2Ev(
// CHECK-NOT: @_ZN1VD2Ev(
// CHECK: call {{.*}}i1 @_Z7post_okv()
// CHECK: ret void

// CHECK-LABEL: define {{.*}}void @_ZN1SD1Ev(
// CHECK-NOT: call void @_ZN1SD2Ev(
// CHECK: call {{.*}}i1 @_Z6pre_okv()
// CHECK: call void @_Z4bodyv()
// CHECK: call void @_ZN1MD1Ev(
// CHECK: call void @_ZN1BD2Ev(
// CHECK: call void @_ZN1VD2Ev(
// CHECK: call {{.*}}i1 @_Z7post_okv()
// CHECK: ret void

struct U : virtual V {
  ~U() pre(pre_ok());
};
U::~U() { body(); }

// CHECK-LABEL: define {{.*}}void @_ZN1UD1Ev(
// CHECK-NOT: @_Z6pre_okv
// CHECK: call void @_ZN1UD2Ev(
// CHECK: call void @_ZN1VD2Ev(
// CHECK: ret void
