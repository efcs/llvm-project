// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// Under P3097 a virtual call checks the interface contracts of the named
// function in the caller's translation unit (in a wrapper, or at the call
// site for a C-variadic function), so a predicate declaring variables in a
// GNU statement expression is evaluated there: a local variable is the
// wrapper's own, and a static local variable is the one object the
// function's definition uses, with vague linkage, mangled in the
// specifier's scope.

extern int flag;

struct B {
  virtual int f(int x) pre(({ int k = x; static int n = flag; ++n + k > 0; }));
  virtual int g(int c, ...) pre(({ int k = c; static int m = flag; ++m + k > 0; }));
};

// CHECK-DAG: @_ZZN1B1fEiEc_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZGVZN1B1fEiEc_1n = linkonce_odr global i64 0, comdat
// CHECK-DAG: @_ZZN1B1gEizEc_1m = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZGVZN1B1gEizEc_1m = linkonce_odr global i64 0, comdat
// CHECK-DAG: define internal {{.*}} @_ZN1B1fEi.__contract_wrapper(
int callf(B &b) { return b.f(1); }
int callg(B &b) { return b.g(1, 2); }
