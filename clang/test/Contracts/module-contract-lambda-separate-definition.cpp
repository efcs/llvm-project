// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   %t/M.cppm -emit-module-interface -o %t/M.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -fmodule-file=M=%t/M.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -I%t \
// RUN:   %t/G.cppm -emit-module-interface -o %t/G.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -I%t \
// RUN:   -fmodule-file=G=%t/G.pcm %t/G-use.cpp -emit-llvm -o - | FileCheck %t/G-use.cpp

// An inline function of a module interface declared with a lambda in its
// precondition and defined later in the interface with a lambda in its body.
// The two closure types are distinct local entities of the function, the
// predicate's numbered within its function contract specifier, and an
// importer keeps them apart: the predicate's closure type has the function's
// first declaration as its context and is merged by its index there, not as
// an anonymous declaration of its declaration context, so it is not merged
// with the body's.  The same holds for an inline function defined, with its
// contracts, in a header included both in a module's global module fragment
// and in the importer.

//--- M.cppm
export module M;
export inline int g(int x) pre([](int v) { return v > 0; }(x));
inline int g(int x) { auto l = [](int v) { return v + 1; }; return l(x); }

//--- Use.cpp
import M;
int use(int a) { return g(a); }

// CHECK-LABEL: define {{.*}} i32 @_ZW1M1gi(
// CHECK: call {{.*}} i1 @_ZZW1M1giEc_NKUliE_clEi(
// CHECK: call {{.*}} i32 @_ZZW1M1giENKUliE_clEi(

//--- hdr.h
#ifndef HDR_H
#define HDR_H
inline int hf(int x) pre([](int v) { return v > 0; }(x)) {
  auto l = [](int v) { return v + 1; };
  return l(x);
}
#endif

//--- G.cppm
module;
#include "hdr.h"
export module G;
export int gf(int x) { return hf(x); }

//--- G-use.cpp
#include "hdr.h"
import G;
int use(int a) { return gf(a) + hf(a); }

// CHECK-LABEL: define {{.*}} i32 @_Z2hfi(
// CHECK: call {{.*}} i1 @_ZZ2hfiEc_NKUliE_clEi(
// CHECK: call {{.*}} i32 @_ZZ2hfiENKUliE_clEi(
