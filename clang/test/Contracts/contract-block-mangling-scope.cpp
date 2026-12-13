// RUN: %clang_cc1 -std=c++26 -fcontracts -fblocks -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A block literal in a function contract specifier is numbered within the
// specifier, like a closure type (and like a block literal in a default
// argument), and the local entities of its body are encoded with the
// specifier: Z <function encoding> Ec [<contract-specifier number>] _ Ub...
// A block literal in the body is numbered in the body.

// CHECK-DAG: @_ZZZ2fbiEc_Ub_E1n = linkonce_odr
// CHECK-DAG: @_ZZZ2fbiEc0_Ub_E1n = linkonce_odr
// CHECK-DAG: @_ZZZ2fbiEUb_E1n = linkonce_odr
inline int fb(int x)
  pre(^{ static int n = 0; return ++n > 0; }())
  post(r: ^{ static int n = 0; return ++n > 0; }())
{
  return ^{ static int n = 0; return ++n; }() + x;
}

int use(int a) { return fb(a); }
