// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -Wno-TU-local-entity-exposure %t/M.cppm -emit-module-interface -o %t/M.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -fmodule-file=M=%t/M.pcm %t/M-impl.cpp -emit-llvm -o - | FileCheck %t/M-impl.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -fmodule-file=M=%t/M.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -Wno-TU-local-entity-exposure %t/M.cppm -emit-reduced-module-interface -o %t/M-reduced.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -fmodule-file=M=%t/M-reduced.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -I%t -Wno-undefined-inline \
// RUN:   %t/G.cppm -emit-module-interface -o %t/G.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -I%t \
// RUN:   -fmodule-file=G=%t/G.pcm %t/G-use.cpp -emit-llvm -o - | FileCheck %t/G-use.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -x c++-header %t/pch.h -emit-pch -o %t/pch.pch
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -include-pch %t/pch.pch %t/pch-use.cpp -emit-llvm -o - | FileCheck %t/pch-use.cpp

// The closure types of the lambda-expressions in the contracts of a function's
// first declaration are the ones its definition evaluates, and they are
// numbered within their function contract specifier (`Ec_`), apart from the
// closure types in the definition's body, also when the declaration and the
// definition are in different translation units: a module interface and its
// implementation unit, a module interface and an importer that instantiates
// or emits an inline function, a header in a global module fragment and in
// the importer, or a precompiled header.  The body's numbers do not depend on
// the contracts of a declaration read from another translation unit.

//--- M.cppm
export module M;

export int f(int x) pre([](int v) { return v > 0; }(x));

export inline int h(int x) pre([](int v) { return v > 0; }(x)) {
  auto l = [](int v) { return v + 1; };
  return l(x);
}

export template <class T> T t(T x) pre([](T v) { return v > 0; }(x));
template <class T> T t(T x) { auto l = [](T v) { return v + 1; }; return l(x); }

//--- M-impl.cpp
module M;
int f(int x) { auto l = [](int v) { return v + 1; }; return l(x); }

// CHECK-LABEL: define {{.*}} i32 @_ZW1M1fi(
// CHECK: call {{.*}} i1 @_ZZW1M1fiEc_NKUliE_clEi(
// CHECK: call {{.*}} i32 @_ZZW1M1fiENKUliE_clEi(
// CHECK-LABEL: define {{.*}} i1 @_ZZW1M1fiEc_NKUliE_clEi(
// CHECK-LABEL: define {{.*}} i32 @_ZZW1M1fiENKUliE_clEi(

//--- Use.cpp
import M;
int use(int a) { return f(a) + h(a) + t(a); }

// CHECK-LABEL: define {{.*}} i32 @_ZW1M1hi(
// CHECK: call {{.*}} i1 @_ZZW1M1hiEc_NKUliE_clEi(
// CHECK: call {{.*}} i32 @_ZZW1M1hiENKUliE_clEi(
// CHECK-LABEL: define {{.*}} i32 @_ZW1M1tIiET_S1_(
// CHECK: call {{.*}} i1 @_ZZW1M1tIiET_S1_Ec_NKUliE_clEi(
// CHECK: call {{.*}} i32 @_ZZW1M1tIiET_S1_ENKUliE_clEi(

//--- hdr.h
#ifndef HDR_H
#define HDR_H
inline int hg(int x) pre([](int v) { return v > 0; }(x));
#endif

//--- G.cppm
module;
#include "hdr.h"
export module G;
export int gf(int x) { return hg(x); }

//--- G-use.cpp
#include "hdr.h"
import G;
inline int hg(int x) { auto l = [](int v) { return v + 1; }; return l(x); }
int use(int a) { return gf(a) + hg(a); }

// CHECK-LABEL: define {{.*}} i32 @_Z2hgi(
// CHECK: call {{.*}} i1 @_ZZ2hgiEc_NKUliE_clEi(
// CHECK: call {{.*}} i32 @_ZZ2hgiENKUliE_clEi(

//--- pch.h
inline int f(int x) pre([](int v) { return v > 0; }(x));
template <class T> T t(T x) pre([](T v) { return v > 0; }(x));

//--- pch-use.cpp
inline int f(int x) {
  auto l = [](int v) { return v + 1; };
  return l(x);
}
template <class T> T t(T x) {
  auto l = [](T v) { return v + 1; };
  return l(x);
}
int use(int a) { return f(a) + t(a); }

// CHECK-DAG: define {{.*}} i1 @_ZZ1fiEc_NKUliE_clEi(
// CHECK-DAG: define {{.*}} i32 @_ZZ1fiENKUliE_clEi(
// CHECK-DAG: define {{.*}} i1 @_ZZ1tIiET_S0_Ec_NKUliE_clEi(
// CHECK-DAG: define {{.*}} i32 @_ZZ1tIiET_S0_ENKUliE_clEi(
