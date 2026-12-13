// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: cd %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface C.cppm -o C.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface D.cppm -o D.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fmodule-file=C=C.pcm \
// RUN:   -fmodule-file=D=D.pcm -fsyntax-only -verify use.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-reduced-module-interface C.cppm -o C-reduced.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-reduced-module-interface D.cppm -o D-reduced.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fmodule-file=C=C-reduced.pcm \
// RUN:   -fmodule-file=D=D-reduced.pcm -fsyntax-only -verify use.cpp

// One header, included in the global module fragments of two module units,
// declares functions -- non-defining ones as well as an inline definition --
// whose predicates contain lambdas.  The declarations merged from the two
// module files are the same tokens and have the same contract specifiers, so
// an importer of both may call them (module-gmf-header-lambda-predicate.cpp
// covers the inline definition and the rejected forms).

//--- h.h
void f() pre([] { return true; }());
int g(const int x) pre(([x] { return x > 0; })()) post(r : r == x);
inline int h(const int x) pre(x > 0) post(r : r >= x) { return x; }

//--- C.cppm
module;
#include "h.h"
export module C;
export using ::f;
export using ::g;
export using ::h;

//--- D.cppm
module;
#include "h.h"
export module D;
export using ::f;
export using ::g;
export using ::h;

//--- use.cpp
// expected-no-diagnostics
import C;
import D;

void use_header_lambda_contract() {
  f();
  (void)g(1);
  h(2);
}
