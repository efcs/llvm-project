// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A local class declared in a GNU statement expression in a lambda's own
// function contract specifier is local to the lambda's call operator and
// mangled in the specifier's scope,
//   Z <call operator encoding> Ec [<contract-specifier number>] _ <name>
// apart from a same-named local class of the lambda's body, in an inline
// function and in an instantiation of a function template.

// An empty local class (nothing to emit), and one whose member function is
// used.
// CHECK-DAG: define linkonce_odr {{.*}}void @_ZZ2efiENKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2efiENKUliE0_clEiEc_N1L1gEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2efiENKUliE0_clEiEN1L1gEv(
inline int ef(int a) {
  auto l = [](int x) pre(({ struct L {}; true; })) {};
  l(a);
  auto l2 = [](int x)
    pre(({ struct L { int g() { return 1; } }; L().g() > 0; }))
  {
    struct L { int g() { return 2; } };
    return x + L().g();
  };
  return l2(a);
}

// CHECK-DAG: define linkonce_odr {{.*}}void @_ZZ2etIiEiT_ENKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2etIiEiT_ENKUliE0_clEiEc_N1L1gEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2etIiEiT_ENKUliE0_clEiEN1L1gEv(
template <class T> int et(T a) {
  auto l = [](int x) pre(({ struct L {}; true; })) {};
  l(a);
  auto l2 = [](int x)
    pre(({ struct L { int g() { return 3; } }; L().g() > 0; }))
  {
    struct L { int g() { return 4; } };
    return x + L().g();
  };
  return l2(a);
}

int use(int a) { return ef(a) + et(a); }
