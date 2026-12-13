// RUN: %clang_cc1 -std=c++26 -fcontracts -ast-print %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -ast-print %s > %t.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only %t.cpp

// -ast-print prints a lambda's function contract specifiers, with or without
// a parameter list.  The output reparses.

auto l = [](const int v) pre(v > 0) post(r : r > 0) { return v; };
auto m = [] pre(true) { return 1; };
auto n = [](const int v) -> int post(r : r == v) { return v; };

// CHECK: [](const int v) pre(v > 0) post(r : r > 0) {
// CHECK: [] pre(true) {
// CHECK: [](const int v) -> int post(r : r == v) {
