// Code completion inside contract predicates offers the function's
// parameters (as const, [expr.prim.id.unqual]), the result name in a
// postcondition, and members through a parameter.
bool check(int);
int gl;
struct S { int member; bool ok() const; };

int f(const int x, const int y, const S s)
  pre(check(x))
  // RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -code-completion-at=%s:%(line-1):9 %s -o - | FileCheck -check-prefix=CHECK-PRE %s
  // CHECK-PRE: COMPLETION: check : [#bool#]check(<#int#>)
  post(r : r > x && y)
  // RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -code-completion-at=%s:%(line-1):12 %s -o - | FileCheck -check-prefix=CHECK-POST %s
  // CHECK-POST: COMPLETION: gl : [#int#]gl
  // CHECK-POST: COMPLETION: r : [#{{(const )?}}int#]r
  // CHECK-POST: COMPLETION: x : [#const int#]x
  // CHECK-POST: COMPLETION: y : [#const int#]y
  post(s.member > 0) {
  // RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -code-completion-at=%s:%(line-1):10 %s -o - | FileCheck -check-prefix=CHECK-MEMBER %s
  // CHECK-MEMBER: COMPLETION: member : [#int#]member
  // CHECK-MEMBER: COMPLETION: ok : [#bool#]ok()[# const#]
  contract_assert(x > gl);
  // RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -code-completion-at=%s:%(line-1):23 %s -o - | FileCheck -check-prefix=CHECK-ASSERT %s
  // CHECK-ASSERT: COMPLETION: gl : [#int#]gl
  // CHECK-ASSERT: COMPLETION: x : [#const int#]x
  return x;
}
