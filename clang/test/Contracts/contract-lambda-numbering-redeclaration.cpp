// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// The closure types of the lambda-expressions in the contracts of a
// function's first declaration and those in its definition are numbered
// apart, the former within their function contract specifier (`Ec_`), whether
// or not the definition is the first declaration: the definition's own lambda
// must not get the mangled name of the predicate's, and its number does not
// depend on the first declaration's contracts.

inline int f(int x) pre([](int v) { return v > 0; }(x));
inline int f(int x) {
  auto l = [](int v) { return v + 41; };
  return l(x);
}

struct S {
  inline int m(int x) pre([](int v) { return v > 0; }(x));
};
int S::m(int x) {
  auto l = [](int v) { return v + 1; };
  return l(x);
}

template <class T> T t(T x) pre([](T v) { return v > 0; }(x));
template <class T> T t(T x) {
  auto l = [](T v) { return v + 1; };
  return l(x);
}

int use(int a) { return f(a) + S().m(a) + t(a); }

// CHECK-LABEL: define linkonce_odr noundef i32 @_Z1fi(
// CHECK: call noundef zeroext i1 @_ZZ1fiEc_NKUliE_clEi(
// CHECK: call noundef i32 @_ZZ1fiENKUliE_clEi(
// CHECK-LABEL: define linkonce_odr noundef i32 @_ZN1S1mEi(
// CHECK: call noundef zeroext i1 @_ZZN1S1mEiEc_NKUliE_clEi(
// CHECK: call noundef i32 @_ZZN1S1mEiENKUliE_clEi(
// CHECK-LABEL: define linkonce_odr noundef i32 @_Z1tIiET_S0_(
// CHECK: call noundef zeroext i1 @_ZZ1tIiET_S0_Ec_NKUliE_clEi(
// CHECK: call noundef i32 @_ZZ1tIiET_S0_ENKUliE_clEi(
