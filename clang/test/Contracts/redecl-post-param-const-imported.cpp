// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/M.cppm -emit-module-interface -o %t/M.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/M-impl.cpp -fmodule-file=M=%t/M.pcm -fsyntax-only -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/M.cppm -emit-reduced-module-interface -o %t/M-reduced.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/M-impl.cpp -fmodule-file=M=%t/M-reduced.pcm -fsyntax-only -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts -x c++-header %t/PCH.h -emit-pch -o %t/PCH.pch
// RUN: %clang_cc1 -std=c++26 -fcontracts -include-pch %t/PCH.pch %t/UsePCH.cpp -fsyntax-only -verify

// A parameter odr-used in a postcondition must be const on every declaration
// of the function ([dcl.contract.func]), including declarations in a
// translation unit that sees the first one through a module interface or a
// precompiled header.

//--- M.cppm
export module M;
export int from_module(const int value) post(value > 0);

//--- M-impl.cpp
module M;
int from_module(const int middle);
int from_module(int final); // expected-error {{parameter 'final' referenced in contract postcondition must be declared const}}
// expected-note@M.cppm:2 {{odr-used in a postcondition here}}

//--- PCH.h
int from_pch(const int value) post(value > 0);

//--- UsePCH.cpp
int from_pch(const int middle);
int from_pch(int final); // expected-error {{parameter 'final' referenced in contract postcondition must be declared const}}
// expected-note@PCH.h:1 {{odr-used in a postcondition here}}
