// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-unknown-linux-gnu -fcxx-exceptions -fexceptions -emit-llvm -o - %s | FileCheck %s

// A virtual call in a destructor's precondition resolves to the destructor's
// own class's final overrider ([class.cdtor]): the vtable pointer
// is set to the class's vtable before the precondition, and is not elided for
// an empty body.  Runnable/dtor-pre-virtual-call-vptr-run.cpp runs it.

struct P {
  virtual int id() const;
  ~P() pre(id() == 1);
};
P::~P() {}

// CHECK-LABEL: define {{.*}}void @_ZN1PD2Ev(
// CHECK: store ptr getelementptr {{.*}}@_ZTV1P
// CHECK: %vtable = load ptr
// CHECK: {{call|invoke}} noundef i32 %
// CHECK: ret void

// A function-try-block does not cover the precondition, which is evaluated
// ahead of it, with the vtable pointer already set.
struct Q {
  virtual int id() const;
  ~Q() pre(id() == 1);
};
void body();
Q::~Q() try {
  body();
} catch (...) {
}

// CHECK-LABEL: define {{.*}}void @_ZN1QD2Ev(
// CHECK: store ptr getelementptr {{.*}}@_ZTV1Q
// CHECK: %vtable = load ptr
// CHECK: {{call|invoke}} noundef i32 %
// CHECK: ret void
