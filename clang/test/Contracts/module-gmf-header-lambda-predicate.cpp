// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: cd %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface A.cppm -o A.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface B.cppm -o B.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface C.cppm -o C.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface D.cppm -o D.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fmodule-file=A=A.pcm \
// RUN:   -fmodule-file=B=B.pcm -fsyntax-only -verify use-ab.cpp
// RUN: not %clang_cc1 -std=c++26 -fcontracts -fmodule-file=A=A.pcm \
// RUN:   -fmodule-file=C=C.pcm -fsyntax-only use-ac.cpp 2>&1 | FileCheck use-ac.cpp
// RUN: not %clang_cc1 -std=c++26 -fcontracts -fmodule-file=A=A.pcm \
// RUN:   -fmodule-file=D=D.pcm -fsyntax-only use-ad.cpp 2>&1 | FileCheck use-ad.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -emit-header-unit -xc++-user-header hu1.h -o hu1.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -emit-header-unit -xc++-user-header hu2.h -o hu2.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -fmodule-file=hu1.pcm -fmodule-file=hu2.pcm -fsyntax-only -verify \
// RUN:   use-hu.cpp

// One textual header whose function declaration has a lambda in its
// predicate, included in the global module fragments of two module units
// (A, B) or in two header units (hu1.h, hu2.h): the declarations merged from
// the two module files are the same tokens, which satisfy the one-definition
// rule ([dcl.contract.func] compares the predicates as if in function
// definitions; the closure types correspond), so they have the same contract
// specifiers and are accepted.  What is
// rejected is a lambda written again: the same text in another header (C)
// is a second lambda-expression, and different tokens (D) differ anyway
// (module-partition-lambda-predicate.cpp and
// header-unit-lambda-predicate-renamed.cpp are the named-module and
// header-unit forms).

//--- h.h
inline int f(int x) pre([x] { return x > 0; }()) { return x; }

//--- h-copy.h
inline int f(int x) pre([x] { return x > 0; }()) { return x; }

//--- h-other.h
inline int f(int x) pre([x] { return x > 1; }()) { return x; }

//--- A.cppm
module;
#include "h.h"
export module A;
export using ::f;

//--- B.cppm
module;
#include "h.h"
export module B;
export using ::f;

//--- C.cppm
module;
#include "h-copy.h"
export module C;
export using ::f;

//--- D.cppm
module;
#include "h-other.h"
export module D;
export using ::f;

//--- use-ab.cpp
// expected-no-diagnostics
import A;
import B;
int use() { return f(1); }

//--- use-ac.cpp
// CHECK: error: function redeclaration differs in contract specifier sequence
import A;
import C;
int use() { return f(1); }

//--- use-ad.cpp
// CHECK: error: function redeclaration differs in contract specifier sequence
import A;
import D;
int use() { return f(1); }

//--- hu1.h
#include "h.h"

//--- hu2.h
#include "h.h"

//--- use-hu.cpp
// expected-no-diagnostics
import "hu1.h";
import "hu2.h";
int use() { return f(1); }
