// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: cd %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -emit-header-unit -xc++-user-header a.h -o a.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -emit-header-unit -xc++-user-header b.h -o b.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -fmodule-file=a.pcm -fmodule-file=b.pcm use-hu.cpp -fsyntax-only -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts m1.cppm -emit-module-interface -o m1.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts m2.cppm -emit-module-interface -o m2.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fmodule-file=m1=m1.pcm -fmodule-file=m2=m2.pcm use-gmf.cpp -fsyntax-only -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -emit-header-unit -xc++-user-header c.h -o c.pcm
// RUN: not %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -fmodule-file=a.pcm -fmodule-file=c.pcm use-value.cpp -fsyntax-only 2>&1 | FileCheck use-value.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -emit-header-unit -xc++-user-header d.h -o d.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -emit-header-unit -xc++-user-header e.h -o e.pcm
// RUN: not %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units -fmodule-file=d.pcm -fmodule-file=e.pcm use-function.cpp -fsyntax-only 2>&1 | FileCheck use-function.cpp

// Two first declarations of `f` in different header units (or global module
// fragments) name, in the same predicate, a constexpr constant from an
// unnamed namespace.  Each translation unit has its own such constant, but
// [basic.def.odr] lets corresponding names in two definitions refer to
// different non-volatile const objects with internal linkage that have the
// same literal type and constant initializer and are not odr-used, so the
// predicates are the same and the declarations are accepted.  Constants with
// different values, or a function from an unnamed namespace, which that
// exemption does not cover, still make the contract specifiers differ.

//--- tl.h
#ifndef TL_H
#define TL_H
namespace { constexpr int kAnon = 3; }
#endif

//--- a.h
#include "tl.h"
int f(int x) pre(x > kAnon);

//--- b.h
#include "tl.h"
int f(int x) pre(x > kAnon);

//--- c.h
namespace { constexpr int kAnon = 4; }
int f(int x) pre(x > kAnon);

//--- tlf.h
#ifndef TLF_H
#define TLF_H
namespace { constexpr int limit() { return 3; } }
#endif

//--- d.h
#include "tlf.h"
int g(int x) pre(x > limit());

//--- e.h
#include "tlf.h"
int g(int x) pre(x > limit());

//--- use-hu.cpp
// expected-no-diagnostics
import "a.h";
import "b.h";
int use() { return f(1); }

//--- m1.cppm
module;
#include "a.h"
export module m1;
export inline int use1() { return f(1); }

//--- m2.cppm
module;
#include "b.h"
export module m2;
export inline int use2() { return f(1); }

//--- use-gmf.cpp
// expected-no-diagnostics
import m1;
import m2;
int main() { return use1() + use2(); }

//--- use-value.cpp
// CHECK: error: function redeclaration differs in contract specifier sequence
import "a.h";
import "c.h";
int use() { return f(1); }

//--- use-function.cpp
// CHECK: error: function redeclaration differs in contract specifier sequence
import "d.h";
import "e.h";
int use() { return g(1); }
