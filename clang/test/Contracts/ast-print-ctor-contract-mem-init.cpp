// RUN: %clang_cc1 -std=c++26 -fcontracts -ast-print %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -ast-print %s > %t.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only %t.cpp

// -ast-print puts a constructor's function contract specifiers after the
// declarator, before the ctor-initializer, which begins the function-body
// (not after the mem-initializer-list, where they do not parse).  The
// output reparses.

struct S {
  int x;
  S(int y) pre(y > 0) : x(y) {}
  S(const int y, int z) pre(y > 0) post(x == y) : x(y + z) {}
  S() : x(0) {}
};

// CHECK: S(int y) pre(y > 0) : x(y) {
// CHECK: S(const int y, int z) pre(y > 0) post(this->x == y) : x(y + z) {
// CHECK: S() : x(0) {
