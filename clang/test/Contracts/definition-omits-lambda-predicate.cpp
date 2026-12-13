// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A definition that omits the contracts of the first declaration, whose
// predicate passes a lambda to a function template, is valid.  It once was
// rejected ("no viable conversion from '(lambda)' to '(lambda)'"):
// the definition was given a copy of the contracts, which rebuilt the lambda
// as a new closure type that the specialization deduced from the original
// could not accept.  The contracts now stay with the first declaration, so
// the closure type the definition uses is the first declaration's.

// expected-no-diagnostics

template <class F> bool call(F f, int v) { return f(v); }

// CHECK-LABEL: define {{.*}} i32 @_Z1ni(
// CHECK: call {{.*}} i1 @{{"?}}_Z4callIZ1niE{{.*}}EbT_i{{"?}}(
// CHECK: ret i32
int n(int x) pre(call([](int v) { return v > 0; }, x));
int n(int y) { return y; }

// INL-LABEL: define {{.*}} i32 @_Z7inline_i(
// INL: call {{.*}} i1 @_Z4callIZ7inline_iEc_UliE_EbT_i(
// INL: ret i32
inline int inline_(int x) pre(call([](int v) { return v > 0; }, x));
inline int inline_(int y) { return y; }
int use_inline(int a) { return inline_(a); }

struct S {
  int m;
  bool method(int x) pre(call([this](int v) { return v > m; }, x));
};
bool S::method(int y) { return y > 0; }

template <class T> T t(T x) pre(call([](int v) { return v > 0; }, x));
template <class T> T t(T y) { return y; }
int use_t(int a) { return t(a); }
