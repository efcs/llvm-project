// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -ast-dump %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck --check-prefix=CG %s
// expected-no-diagnostics

// An immediate invocation as the whole predicate of a contract assertion (a
// consteval lambda called in place, or a consteval function) is already a
// full-expression: the predicate is the constant, with the cleanups of the
// closure object inside it, on a declaration, a member declaration whose
// definition omits the contracts, a postcondition and a contract_assert; and
// the assertion is still emitted.

int f(int x) pre([]() consteval { return true; }());
int f(int x) { return x; }
struct S {
  int m(int x) pre([]() consteval { return true; }());
  int n(int x) post(r: []() consteval { return true; }());
};
int S::m(int x) { return x; }
int S::n(int x) { return x; }
consteval bool ce() { return true; }
int g(int x) pre(ce()) post(r: ce()) { contract_assert(ce()); return x; }
void h(int x) {
  contract_assert([]() consteval { return true; }());
  contract_assert(x >= 0 && []() consteval { return true; }());
}
int use(int x) { return f(x) + S().m(x) + S().n(x) + g(x); }

// CHECK: FunctionDecl {{.*}} f 'int (int)'
// CHECK-NEXT: ParmVarDecl
// CHECK-NEXT: ContractSpecifierDecl {{.*}} <col:14, col:51> col:14 pre 1 post 0
// CHECK-NEXT: ContractStmt {{.*}} <col:14, col:51> pre
// CHECK-NEXT: ConstantExpr {{.*}} 'bool'
// CHECK-NEXT: value: Int 1
// CHECK-NEXT: ExprWithCleanups {{.*}} 'bool'

// CG-LABEL: define dso_local noundef i32 @_Z1fi(
// CG: br i1 true, label %contract.end, label %contract.violation.trap.handler
// CG-LABEL: define dso_local noundef i32 @_ZN1S1nEi(
// CG: br i1 true, label %contract.end, label %contract.violation.trap.handler
// CG-LABEL: define dso_local void @_Z1hi(
// CG: br i1 true, label %contract.end, label %contract.violation.trap.handler
