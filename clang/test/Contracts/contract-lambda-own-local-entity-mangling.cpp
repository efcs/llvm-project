// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A static anonymous union and an enumeration declared in a GNU statement
// expression in a lambda's own precondition are local to the lambda's call
// operator and mangled in the specifier's scope,
//   Z <call operator encoding> Ec [<contract-specifier number>] _ <name>
// apart from those of the lambda's body (the static, a local class and
// closure types are contract-local-entity-mangling-scope.cpp and
// contract-lambda-own-local-class-mangling.cpp).
// Mirror: gcc/testsuite/g++.dg/contracts/cpp26/contract-local-entity-mangling.C
// in the gnu_gcc fork.

template <class U> int ident(U u) { return u; }

// A static anonymous union, named by its first member.
// CHECK-DAG: @_ZZZ2aniENKUliE_clEiEc_1p = linkonce_odr global
// CHECK-DAG: @_ZZZ2aniENKUliE_clEiE1p = linkonce_odr global
inline int an(int x) {
  auto l = [](int y) -> int
    pre(({ static union { int p; float q; }; ++p > y; }))
  { static union { int p; float q; }; return ++p; };
  return l(x);
}

// An enumeration, seen through a template argument, and a local class using
// it.
// CHECK-DAG: define linkonce_odr {{.*}} @_Z5identIZZ2eniENKUliE_clEiEc_1EEiT_(
// CHECK-DAG: define linkonce_odr {{.*}} @_Z5identIZZ2eniENKUliE_clEiE1EEiT_(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2eniENKUliE_clEiEc_N1T1gEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2eniENKUliE_clEiEN1T1gEv(
inline int en(int x) {
  auto l = [](int y) -> int
    pre(({ enum E { a, b };
           struct T { E e; int g() { return e; } };
           T{b}.g() + ident(b) > y; }))
  {
    enum E { c };
    struct T { E e; int g() { return e + 5; } };
    return T{c}.g() + ident(c);
  };
  return l(x);
}

int use(int a) { return an(a) + en(a); }
