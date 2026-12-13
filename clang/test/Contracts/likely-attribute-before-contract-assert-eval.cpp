// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fexperimental-new-constant-interpreter -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -DNO_ERRORS -ast-dump %s | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu \
// RUN:   -fcontract-evaluation-semantic=quick_enforce -emit-llvm -DNO_ERRORS \
// RUN:   -o - %s | FileCheck --check-prefix=IR %s

// An attribute-specifier-seq before an assertion statement appertains to the
// statement (see also likely-attribute-before-contract-assert.cpp): the
// AST wraps the assertion in an AttributedStmt, and the assertion is
// evaluated as before, in constant evaluation (both evaluators) and in the
// generated code.

void f(int x) {
  [[likely]] contract_assert(x > 0);
}
// CHECK-LABEL: FunctionDecl {{.*}} f 'void (int)'
// CHECK: AttributedStmt
// CHECK-NEXT: LikelyAttr
// CHECK-NEXT: ContractStmt {{.*}} contract_assert

void g(int x) {
  if (x)
    [[unlikely]] contract_assert(x > 1);
}
// CHECK-LABEL: FunctionDecl {{.*}} g 'void (int)'
// CHECK: AttributedStmt
// CHECK-NEXT: UnlikelyAttr
// CHECK-NEXT: ContractStmt {{.*}} contract_assert

// The check is emitted inside the attributed statement.
// IR-LABEL: define {{.*}} @_Z1fi(
// IR: br i1
// IR-LABEL: define {{.*}} @_Z1gi(
// IR: br i1
// IR: br i1

#ifndef NO_ERRORS
constexpr int c(int x) {
  [[likely]] contract_assert(x > 1); // expected-error {{contract failed during execution of constexpr function}}
  return x;
}
constexpr int c_ok = c(5);
constexpr int c_bad = c(0); // expected-error {{constexpr variable 'c_bad' must be initialized by a constant expression}} expected-note {{in call to 'c(0)'}}
#endif
