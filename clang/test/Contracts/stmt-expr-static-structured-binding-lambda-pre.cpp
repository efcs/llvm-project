// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A static structured binding declared in a GNU statement expression in a
// lambda's own precondition is local to the lambda's call operator and
// mangled in the specifier's scope,
//   Z <call operator encoding> Ec [<contract-specifier number>] _ DC <names> E
// apart from one of the same names in the lambda's body, with its guard
// variable.

extern int flag;
struct P { int a, b; };

// CHECK-DAG: @_ZZZ2sbiENKUliE_clEiEc_DC1u1vE = linkonce_odr global %struct.P zeroinitializer, comdat
// CHECK-DAG: @_ZGVZZ2sbiENKUliE_clEiEc_DC1u1vE = linkonce_odr global i64 0, comdat
// CHECK-DAG: @_ZZZ2sbiENKUliE_clEiEDC1u1vE = linkonce_odr global %struct.P zeroinitializer, comdat
inline int sb(int x) {
  auto l = [](int y) -> int
    pre(({ static auto [u, v] = P{flag, 2}; u + v > y; }))
  { static auto [u, v] = P{flag, 3}; return u + v + y; };
  return l(x);
}

int use(int a) { return sb(a); }
