// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: cd %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -emit-header-unit -xc++-user-header a.h -o a.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -emit-header-unit -xc++-user-header b.h -o b.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -emit-header-unit -xc++-user-header c.h -o c.pcm
// RUN: not %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -fmodule-file=a.pcm -fmodule-file=b.pcm -fsyntax-only use-ab.cpp 2>&1 \
// RUN:   | FileCheck use-ab.cpp
// RUN: not %clang_cc1 -std=c++26 -fcontracts -Wno-experimental-header-units \
// RUN:   -fmodule-file=a.pcm -fmodule-file=c.pcm -fsyntax-only use-ac.cpp 2>&1 \
// RUN:   | FileCheck use-ac.cpp

// A redeclaration that repeats a predicate containing a lambda never has the
// same contract specifiers, because each lambda-expression has its own
// closure type.  This holds wherever both declarations are visible: in
// one translation unit, through a PCH, and through header units and named
// modules, where two header units declaring f with such a predicate are
// diagnosed rather than merged silently, even when spelled identically.
// With the parameter renamed, as here, the closure types'
// bodies differ too, and upstream's ODR check of the merged closure type
// reports that as well ("different definitions in different modules").
// The named-module form is module-partition-lambda-predicate.cpp.

//--- a.h
#pragma once
int f(int x) pre([x] { return x > 0; }());

//--- b.h
#pragma once
int f(int y) pre([y] { return y > 0; }());

//--- c.h
#pragma once
int f(int x) pre([x] { return x > 0; }());

//--- use-ab.cpp
// CHECK: error: function redeclaration differs in contract specifier sequence
import "a.h";
import "b.h";
int use() { return f(1); }

//--- use-ac.cpp
// CHECK: error: function redeclaration differs in contract specifier sequence
import "a.h";
import "c.h";
int use() { return f(1); }
