// Code completion in a lambda's postcondition offers its parameters and the
// result name, whose type is still the undeduced placeholder at that point.
auto l = [](int v) pre(v > 0) post(res : res > v) { return v; };
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -code-completion-at=%s:%(line-1):42 %s -o - | FileCheck %s
// CHECK: COMPLETION: res : [#auto#]res
// CHECK: COMPLETION: v : [#int#]v
