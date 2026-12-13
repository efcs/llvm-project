// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce \
// RUN:   -triple x86_64-linux-gnu -debug-info-kind=limited -emit-llvm -o - %s | FileCheck %s

// A postcondition is checked in the function's epilogue, after the return
// statement has been evaluated, but its check carries the location of the
// postcondition itself, so that a debugger stepping into a violated
// postcondition lands on it.  The return keeps its own location.  Each of
// several postconditions carries its own, and so does a postcondition checked
// before the callee destroys a parameter.

int work(int);

int f(const int x)
  pre(x > 0)
  post(r : r > x)
  post(r : r != 0)
{
  contract_assert(x < 100);
  return work(x);
}

// A function returning void: the check is the last thing before the return.
void g(int &x)
      post(x > 0)
{
  x = work(x);
}

// The callee destroys a [[clang::trivial_abi]] parameter, so the
// postcondition is checked before the parameter's destructor runs.
struct [[clang::trivial_abi]] T {
  T(const T &);
  ~T();
  int v;
};

int h(T t)
  post(r : r > 0)
{
  return work(t.v);
}

// CHECK: define {{.*}} @_Z1fi(
// CHECK: br i1 %{{.*}}, label %contract.end, label %contract.violation.trap.handler, !dbg ![[F_PRE:[0-9]+]]
// CHECK: br i1 %{{.*}}, label %contract.end{{.*}}, label %contract.violation.trap.handler, !dbg ![[F_ASSERT:[0-9]+]]
// CHECK: br i1 %{{.*}}, label %contract.end{{.*}}, label %contract.violation.trap.handler, !dbg ![[F_POST1:[0-9]+]]
// CHECK: br i1 %{{.*}}, label %contract.end{{.*}}, label %contract.violation.trap.handler, !dbg ![[F_POST2:[0-9]+]]
// CHECK: ret i32 %{{.*}}, !dbg ![[F_RET:[0-9]+]]
//
// CHECK: define {{.*}} @_Z1gRi(
// CHECK: br i1 %{{.*}}, label %contract.end, label %contract.violation.trap.handler, !dbg ![[G_POST:[0-9]+]]
// CHECK: ret void, !dbg ![[G_RET:[0-9]+]]
//
// CHECK: define {{.*}} @_Z1h1T(
// CHECK: br i1 %{{.*}}, label %contract.end, label %contract.violation.trap.handler, !dbg ![[H_POST:[0-9]+]]
// CHECK: call void @_ZN1TD1Ev(
//
// CHECK-DAG: ![[F_PRE]] = !DILocation(line: 14, column: 3,
// CHECK-DAG: ![[F_POST1]] = !DILocation(line: 15, column: 3,
// CHECK-DAG: ![[F_POST2]] = !DILocation(line: 16, column: 3,
// CHECK-DAG: ![[F_ASSERT]] = !DILocation(line: 18, column: 3,
// CHECK-DAG: ![[F_RET]] = !DILocation(line: 19, column: 3,
// CHECK-DAG: ![[G_POST]] = !DILocation(line: 24, column: 7,
// CHECK-DAG: ![[G_RET]] = !DILocation(line: 27, column: 1,
// CHECK-DAG: ![[H_POST]] = !DILocation(line: 38, column: 3,
