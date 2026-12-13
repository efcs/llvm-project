// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu \
// RUN:   %t/C.cppm -emit-module-interface -o %t/C.pcm
// RUN: rm %t/C.cppm
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu \
// RUN:   -fmodule-file=C=%t/C.pcm %t/use.cpp -emit-llvm -o - | FileCheck %s

// The text of a contract predicate and the location of the assertion, which
// the violation report carries, are recorded in the module file: an
// importer generating code for the module's inline function takes them from
// there and needs no source file; the module's source is removed before
// the importer runs.

//--- C.cppm
export module C;
export inline int g(int x) pre(x > 0) { return x; }

//--- use.cpp
import C;
int use() { return g(1); }

// CHECK-DAG: c"x > 0\00"
// CHECK-DAG: C.cppm\00"
