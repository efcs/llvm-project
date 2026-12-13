// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// Every local entity declared in a function contract specifier (pre or post),
// outside the body of a lambda there, is numbered within that specifier and
// encoded in its scope,
//   Z <function encoding> Ec [<contract-specifier number>] _ <entity name>
// as a closure type there is (contract-lambda-mangling-scope.cpp): here
// static local variables, local classes and closure types declared in a GNU
// statement expression in a predicate.  The function's body numbers its own,
// so a same-named one there has a distinct name.

extern int flag;

// A static local variable in a precondition, its guard variable, and a local
// class in the second specifier; the body's are numbered on their own.
// CHECK-DAG: @_ZZ1fiEc_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZGVZ1fiEc_1n = linkonce_odr global i64 0, comdat
// CHECK-DAG: @_ZZ1fiE1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1fiEc0_N1S1gEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1fiEN1S1gEv(
inline int f(int x)
  pre(({ static int n = flag; ++n > x; }))
  post(r: ({ struct S { int g() { return 1; } }; S().g() > r; }))
{
  static int n = flag;
  struct S { int g() { return 2; } };
  return ++n + S().g();
}

// Two in one specifier: numbered in order within it.
// CHECK-DAG: @_ZZ1kiEc_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZZ1kiEc_1n_0 = linkonce_odr global i32 0, comdat
inline int k(int x)
  pre(({ static int n = flag; ++n > x; }) &&
      ({ static int n = flag; ++n > x; }))
{ return x; }

// A lambda's own contract specifier: the static in its precondition and the
// one in its body are local to its call operator, in different scopes.
// CHECK-DAG: @_ZZZ1miENKUliE_clEiEc_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZZZ1miENKUliE_clEiE1n = linkonce_odr global i32 0, comdat
inline int m(int x) {
  auto l = [](int y)
    pre(({ static int n = flag; ++n > y; }))
  { static int n = flag; return ++n + y; };
  return l(x);
}

// A closure type in a statement expression: in the specifier's scope, apart
// from the body's.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ3lamiEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ3lamiENKUliE_clEi(
inline int lam(int x)
  pre(({ auto q = [](int z) { return z > 0; }; q(x); }))
{ return [](int z) { return z; }(x); }

// A function template's instantiation.
// CHECK-DAG: @_ZZ2tpIiEbT_Ec_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZZ2tpIiEbT_E1n = linkonce_odr global i32 0, comdat
template <class T> bool tp(T x)
  pre(({ static int n = flag; ++n > x; }))
{ static int n = flag; return ++n > x; }

// A function with external linkage that is not inline: the contents of its
// contract specifiers are treated as an inline function's body, so a static
// local variable there and its guard variable have vague linkage (the body's
// stays internal), as do a local class's member function and a static local
// variable in the body of a lambda there; a closure type is numbered as one
// directly in the predicate is.
// CHECK-DAG: @_ZZ2nfiEc_1n = linkonce_odr global i32 0, comdat
// CHECK-DAG: @_ZGVZ2nfiEc_1n = linkonce_odr global i64 0, comdat
// CHECK-DAG: @_ZZ2nfiE1n = internal global i32 0
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2nfiEc0_NKUliE_clEi(
// CHECK-DAG: @_ZZZ2nfiEc1_NKUliE_clEiE1c = linkonce_odr global i32 0, comdat
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2nfiEc2_N1S1gEv(
int nf(int x)
  pre(({ static int n = flag; ++n > x; }))
  pre(({ auto q = [](int z) { return z > 0; }; q(x); }))
  pre([](int z) { static int c = flag; return ++c > z; }(x))
  post(r: ({ struct S { int g() { return 1; } }; S().g() > r; }))
{ static int n = flag; return ++n + x; }

// A function with internal linkage: its contracts' static local variables
// stay internal.
// CHECK-DAG: @_ZZL2sfiEc_1n = internal global i32 0
// CHECK-DAG: @_ZGVZL2sfiEc_1n = internal global i64 0
static int sf(int x)
  pre(({ static int n = flag; ++n > x; }))
{ return x; }

int use(int a) {
  return f(a) + k(a) + m(a) + lam(a) + tp(a) + nf(a) + sf(a);
}
