// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A lambda with contract assertions of its own, in a function contract
// specifier: its call operator is mangled in the function's specifier
// (`Ec_`, `Ec0_`, ...), and the closure types in the lambda's own contract
// specifiers are mangled in its call operator's.  The shapes of
// lambda-own-contracts-in-contract-specifier.cpp.

// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f1iEc_NKUliE_clEi(
inline int f1(int x) pre([](int q) pre(q > 0) { return q > 0; }(x)) {
  return x;
}

// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f2iEc_NKUliE_clEi(
inline int f2(int x) pre([](int q) post(r: r > 0) { return q; }(x) > 0) {
  return x;
}

// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f3iEc_NKUliE_clEi(
inline int f3(int x) pre([](int q) {
  contract_assert(q > 0);
  return q > 0;
}(x)) {
  return x;
}

// CHECK-DAG: define linkonce_odr {{.*}} @_ZZN1S1gEiEc_NKUliE_clEi(
struct S {
  int g(int x) pre([](int q) pre(q > 0) { return q > 0; }(x));
};
int S::g(int x) { return x; }

// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1tIiEbT_Ec_NKUliE_clEi(
template <class T> bool t(T x) pre([](T q) pre(q > 0) { return q > 0; }(x)) {
  return true;
}
template bool t<int>(int);

// The lambda in a postcondition, the second specifier.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f6iEc0_NKUliE_clEi(
inline int f6(int x)
  pre(x != 3)
  post(r: [](const int q) pre(q > 0) post(s: s == q) { return q; }(r) > 0) {
  return x;
}

// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f7iEc_NKUlT_E_clIiEEDaS_(
inline int f7(int x) pre([](auto q) pre(q > 0) post(r: r) { return q > 0; }(x)) {
  return x;
}

// A lambda in the lambda's own precondition and one in its own
// postcondition: numbered in the call operator's specifiers.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ4nestiEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ4nestiEc_NKUliE_clEiEc_NKUlvE_clEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ4nestiEc_NKUliE_clEiEc0_NKUlbE_clEb(
inline int nest(int x)
  pre([x](int q)
        pre([=] { return x > 0 && q > 0; }())
        post(r: [](bool b) { return b; }(r)) { return q > 0; }(x)) {
  return x;
}

// A lambda with its own precondition in the lambda's body.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ5nestbiEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ5nestbiEc_NKUliE_clEiENKUliE_clEi(
inline int nestb(int x)
  pre([](int q) { return [](int w) pre(w > 0) { return w > 0; }(q); }(x)) {
  return x;
}

// An explicit capture named in the lambda's own precondition.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2k1iEc_NKUliE_clEi(
inline int k1(int x) pre([x](int q) pre(x > 0) { return q > 0; }(x)) {
  return x;
}

int use(int a) {
  S s;
  return f1(a) + f2(a) + f3(a) + s.g(a) + t(a) + f6(a) + f7(a) + nest(a) +
         nestb(a) + k1(a);
}
