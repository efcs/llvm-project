// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A local class, an enumeration and a static local variable declared in a
// GNU statement expression in the postcondition of a lambda whose return
// type is deduced: the postcondition is rebuilt once the return type is
// known, and each entity keeps the specifier's scope,
//   Z <call operator encoding> Ec [<contract-specifier number>] _ <name>
// in an inline function and in an instantiation of a function template.
// Mirror: gcc/testsuite/g++.dg/contracts/cpp26/contract-local-entity-mangling.C
// (the static) in the gnu_gcc fork.

extern int flag;
template <class U> int ident(U u) { return u; }

// A local class with no member function, with a placeholder trailing return
// type and with none.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2daiENKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2daiENKUliE0_clEi(
inline int da(int a) {
  auto l = [](int x) -> auto
    post(r: ({ struct S { int v; }; S{r}.v > 0; }))
  { return x; };
  auto l2 = [](int x)
    post(r: ({ struct S { int v; }; S{r}.v > 0; }))
  { return x; };
  return l(a) + l2(a);
}

// A local class whose member function is used, apart from the body's.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2dciENKUliE_clEiEc_N1S1gEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2dciENKUliE_clEiEN1S1gEv(
inline int dc(int a) {
  auto l = [](int x)
    post(r: ({ struct S { int v; int g() { return v; } }; S{r}.g() > 0; }))
  {
    struct S { int g() { return 2; } };
    return x + S().g();
  };
  return l(a);
}

// An enumeration, seen through a template argument.
// CHECK-DAG: define linkonce_odr {{.*}} @_Z5identIZZ2deiENKUliE_clEiEc_1EEiT_(
inline int de(int a) {
  auto l = [](int x) -> auto
    post(r: ({ enum E { e1 = 1 }; ident(e1) + r > 0; }))
  { return x; };
  return l(a);
}

// A function template's instantiation.  In ident's signature its template
// parameter is written S1_, a substitution for dt's T_ in the template
// argument, as it is for an enumeration of dt's body (F): how a local
// entity of a function template is mangled in a template argument, not a
// contract matter.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2dtIiEiT_ENKUliE_clEiEc_N1S1gEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_Z5identIZZ2dtIiEiT_ENKUliE_clEiEc_1EEiS1_(
// CHECK-DAG: define linkonce_odr {{.*}} @_Z5identIZ2dtIiEiT_E1FEiS1_(
template <class T> int dt(T a) {
  enum F { f1 = 1 };
  auto l = [](T x)
    post(r: ({ struct S { int v; int g() { return v; } };
               enum E { e1 = 1 };
               S{r}.g() + ident(e1) > 0; }))
  { return x; };
  return l(a) + ident(f1);
}

// A static local variable in the second specifier, a postcondition: numbered
// within it, apart from the precondition's and the body's.
// CHECK-DAG: @_ZZZ2d2iENKUliE_clEiEc_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZZZ2d2iENKUliE_clEiEc0_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZZZ2d2iENKUliE_clEiE1n = linkonce_odr global i32 0, comdat
inline int d2(int a) {
  auto l = [](int y)
    pre(({ static int n = flag; ++n > y; }))
    post(r: ({ static int n = flag; ++n > r; }))
  { static int n = flag; return y + n; };
  return l(a);
}

int use(int a) { return da(a) + dc(a) + de(a) + dt(a) + d2(a); }
