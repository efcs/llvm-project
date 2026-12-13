// RUN: %clang_cc1 -std=c++26 -fcontracts -ast-dump %s | FileCheck %s

// A definition that omits the contracts of the first declaration has no
// contract specifier of its own: the first declaration owns the one specifier,
// whose predicates name the first declaration's parameters.
//
// The AST dump shows the specifier on the first declaration only.

int f(int x) pre(x > 0) post(r : r > 0);
int f(int y) { return y; }

// CHECK:      FunctionDecl {{.*}} f 'int (int)'
// CHECK-NEXT: ParmVarDecl {{.*}} used x 'int'{{$}}
// CHECK-NEXT: ContractSpecifierDecl {{.*}} pre 1 post 1{{$}}
// CHECK:      DeclRefExpr {{.*}} lvalue ParmVar {{.*}} 'x' 'int'
// CHECK:      FunctionDecl {{.*}} prev {{.*}} f 'int (int)'
// CHECK-NEXT: ParmVarDecl {{.*}} used y 'int'{{$}}
// CHECK-NEXT: CompoundStmt
