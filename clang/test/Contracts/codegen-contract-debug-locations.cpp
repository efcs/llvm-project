// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe \
// RUN:   -triple x86_64-linux-gnu -debug-info-kind=limited -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce \
// RUN:   -fcxx-exceptions -fexceptions -triple x86_64-linux-gnu -debug-info-kind=limited \
// RUN:   -emit-llvm -o - %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe \
// RUN:   -fcxx-exceptions -fexceptions -triple x86_64-linux-gnu -debug-info-kind=limited \
// RUN:   -O2 -emit-llvm -o /dev/null %s

// The check of a precondition, and its call of the violation handler, carry
// the source location of the assertion, so that stepping through a function
// goes from the precondition to the body; the body keeps its own.  A
// postcondition's check, in the epilogue, carries its own location, not the
// return's.  Inlining a function with contracts (-O2) leaves no debug
// location attached to the wrong subprogram (the module verifies).

int work(int);

__attribute__((always_inline)) inline int inlined(const int x) pre(x > 0)
    post(r : r > x) {
  return work(x);
}

// CHECK-LABEL: define {{.*}} @_Z1fi(
int f(const int x)
    pre(x > 0)
    post(r : r > x)
{
  return work(x);
}

int g(const int x) { return inlined(x); }

// CHECK: br i1 %{{.*}}, label %contract.end, label %contract.violation, !dbg ![[PRE:[0-9]+]]
// CHECK: contract.violation:
// CHECK-NEXT: call void @{{.*}}, !dbg ![[PRE]]
// CHECK: call {{.*}} @_Z4worki({{.*}}, !dbg ![[BODY:[0-9]+]]
// CHECK: br i1 %{{.*}}, label %contract.end{{.*}}, label %contract.violation{{.*}}, !dbg ![[POST:[0-9]+]]
// CHECK: contract.violation{{[0-9]+}}:
// CHECK-NEXT: call void @{{.*}}, !dbg ![[POST]]
// CHECK: ret i32 %{{.*}}, !dbg ![[RET:[0-9]+]]
//
// CHECK-DAG: ![[PRE]] = !DILocation(line: 26, column: 5,
// CHECK-DAG: ![[BODY]] = !DILocation(line: 29, column: 10,
// CHECK-DAG: ![[POST]] = !DILocation(line: 27, column: 5,
// CHECK-DAG: ![[RET]] = !DILocation(line: 29, column: 3,
