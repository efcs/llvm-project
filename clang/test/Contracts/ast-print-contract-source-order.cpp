// RUN: %clang_cc1 -std=c++26 -fcontracts -ast-print %s | FileCheck %s

// Interleaved preconditions and postconditions are printed in source order.

int source_order(const int x) post(result : result >= x) pre(x > 0)
    post(result : result < 100) pre(x != 42);

// CHECK: int source_order(const int x) post(result : result >= x) pre(x > 0) post(result : result < 100) pre(x != 42);
