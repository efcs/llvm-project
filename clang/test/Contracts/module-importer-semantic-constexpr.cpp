// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore %t/M.cppm -emit-module-interface -o %t/M.ignore.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce %t/M.cppm -emit-module-interface -o %t/M.enforce.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fmodule-file=M=%t/M.ignore.pcm %t/use.cpp -fsyntax-only -verify=observe
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fmodule-file=M=%t/M.ignore.pcm %t/use.cpp -fsyntax-only -verify=enforce
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -fmodule-file=M=%t/M.enforce.pcm %t/use.cpp -fsyntax-only -verify=ignore

// Constant evaluation in an importer checks the contracts of a function
// read from a module interface with the importer's evaluation semantic,
// whatever semantic the interface was built with.

//--- M.cppm
export module M;
export constexpr int f(int x) pre(x > 0) { return x; }

//--- use.cpp
// ignore-no-diagnostics
import M;
constexpr int a = f(0);
// observe-warning@M.cppm:2 {{contract failed during execution of constexpr function}}
// enforce-error@-2 {{constexpr variable 'a' must be initialized by a constant expression}}
// enforce-error@M.cppm:2 {{contract failed during execution of constexpr function}}
// enforce-note@-4 {{in call to 'f(0)'}}
