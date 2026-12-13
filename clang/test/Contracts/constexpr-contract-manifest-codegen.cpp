// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -emit-llvm -o /dev/null -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -O2 -emit-llvm -o /dev/null -verify %s

// Under observe, a precondition false in a manifestly constant-evaluated
// context is reported once, as a warning, whether or not code is generated:
// code generation folds many of these expressions again (a returned
// expression, an aggregate initializer's elements, a read of a constant
// variable), and those folds are not manifestly constant-evaluated, so they
// report nothing.  Each context below has a callee of its own, so -verify
// checks that each is reported exactly once.  The folds of calls that are not
// manifestly constant-evaluated at all are non-mce-false-precondition.cpp.

constexpr int f1(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f2(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f3(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f4(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f5(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f6(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f7(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f8(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f9(int x) pre(x > 0) { return x; }  // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f10(int x) pre(x > 0) { return x; } // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f11(int x) pre(x > 0) { return x; } // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f12(int x) pre(x > 0) { return x; } // expected-warning {{contract failed during execution of constexpr function}}
constexpr int f13(int x) pre(x > 0) { return x; } // expected-warning {{contract failed during execution of constexpr function}}

struct S {
  int a, b;
};
template <int N> struct T {};

constexpr int v1 = f1(0);          // constexpr variable
constinit int v2 = f2(0);          // constinit variable
static_assert(f3(0) == 0);         // static_assert
T<f4(0)> v4;                       // template argument
int v5[f5(0) + 1];                 // array bound
consteval int ce(int x) { return f6(x); }
int v6 = ce(0);                    // consteval call
static const int v7 = f7(0);       // constant-initialized static, read below
int v8 = f8(0) + 1;                // constant initialization of a global
constexpr S v9{f9(0), 1};          // aggregate element, read below
enum E { e10 = f10(0) };           // enumerator

int g11(int k) {
  if constexpr (f11(0) == 0)       // if constexpr
    return k;
  return 0;
}

int g12(int k) {
  switch (k) {
  case f12(0):                     // case label
    return 1;
  }
  return 0;
}

int g13() {
  int a[f13(0) + 1] = {};          // a local array bound: a constant, not a VLA
  return a[0];
}

int use() {
  return v1 + v2 + v5[0] + v6 + v7 + v8 + v9.a + e10;
}
int read_static() { return v7; }
int read_member() { return v9.a; }
