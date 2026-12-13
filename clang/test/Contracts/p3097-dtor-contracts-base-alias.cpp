// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -triple x86_64-unknown-linux-gnu -O2 -disable-llvm-passes -mconstructor-aliases -emit-llvm -o - %s | FileCheck %s
// REQUIRES: x86-registered-target

// A virtual destructor with contract assertions (P3097), whose body is empty,
// whose members need no destruction and whose one base with a nontrivial
// destructor is at offset 0, is emitted as a function of its own rather than
// replaced by that base's base-object destructor, which would drop its
// contract assertions.  The non-virtual cases are
// dtor-contracts-base-alias.cpp.

int g;

struct B { virtual ~B(); };
struct D : B { ~D() override pre(g > 0) post(g == 1) {} };

void use() { D d; }

// CHECK: define {{.*}}void @_ZN1DD2Ev(
