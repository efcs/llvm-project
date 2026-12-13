// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple arm64-apple-macosx14.0.0 -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-apple-macosx14.0.0 -emit-llvm -o - %s | FileCheck %s --check-prefix=X86

// Contract checks on Darwin (the Apple variants of the Itanium C++ ABI,
// where on ARM64 a constructor and a destructor return 'this'): a void
// function with an early return, a reference and a deduced return, and the
// constructor and destructor variants -- the complete-object constructor and
// destructor call the base-object ones, which evaluate the assertions; with
// a virtual base and a postcondition, the complete-object destructor runs
// the body itself, so its postcondition follows the virtual base's
// destruction ([expr.call]).

bool ok(int);
int g;

void v(int x) pre(ok(x)) post(ok(g)) {
  if (x)
    return;
  g = 1;
}
// CHECK-LABEL: define void @_Z1vi(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: ret void

int &r(int &x) pre(ok(x)) post(res : ok(res)) { return x; }
// CHECK-LABEL: define {{.*}}ptr @_Z1rRi(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: ret ptr

auto a(int x) post(res : ok(res)) { return x; }
// CHECK-LABEL: define noundef i32 @_Z1ai(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: load i32, ptr %retval
// CHECK: ret i32 %

struct S {
  int m;
  S(int x) pre(ok(x)) post(ok(m)) : m(x) {}
  ~S() pre(ok(m)) post(ok(g)) {}
};

struct V { ~V(); };
struct W : virtual V {
  ~W() post(ok(g));
};
W::~W() {}

int use(int x) {
  S s(x);
  v(x);
  return r(x) + a(x);
}

// CHECK-LABEL: define noundef ptr @_ZN1WD2Ev(
// CHECK-NOT: @_ZN1VD2Ev
// CHECK: call noundef i1 @_Z2oki(
// CHECK: ret ptr
// CHECK-LABEL: define noundef ptr @_ZN1WD1Ev(
// CHECK-NOT: @_ZN1WD2Ev(
// CHECK: call noundef ptr @_ZN1VD2Ev(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: ret ptr

// CHECK-LABEL: define linkonce_odr noundef ptr @_ZN1SC1Ei(
// CHECK-NOT: @_Z2oki
// CHECK: call noundef ptr @_ZN1SC2Ei(
// CHECK: ret ptr
// CHECK-LABEL: define linkonce_odr noundef ptr @_ZN1SD1Ev(
// CHECK-NOT: @_Z2oki
// CHECK: call noundef ptr @_ZN1SD2Ev(
// CHECK: ret ptr
// CHECK-LABEL: define linkonce_odr noundef ptr @_ZN1SC2Ei(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: ret ptr
// CHECK-LABEL: define linkonce_odr noundef ptr @_ZN1SD2Ev(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: call noundef i1 @_Z2oki(
// CHECK: ret ptr

// X86-LABEL: define void @_ZN1WD1Ev(
// X86-NOT: @_ZN1WD2Ev(
// X86: call void @_ZN1VD2Ev(
// X86: call {{.*}}i1 @_Z2oki(
// X86: ret void
// X86-LABEL: define linkonce_odr void @_ZN1SC2Ei(
// X86: call {{.*}}i1 @_Z2oki(
// X86: call {{.*}}i1 @_Z2oki(
// X86: ret void
