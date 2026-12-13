// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface \
// RUN:   %t/noninline.cppm -o %t/noninline.pcm -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface \
// RUN:   %t/inline.cppm -o %t/inline.pcm -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface \
// RUN:   -I%t %t/gmf.cppm -o %t/gmf.pcm -verify

// The contents of a function contract specifier have the properties of an
// inline function's body, whether or not the function is inline, so for
// TU-locality they are treated as inline: a closure type there is numbered
// within its specifier and takes the function's linkage (the function's
// contract assertions may be evaluated in any translation unit that calls
// it), so a lambda in the contract of an exported function, inline or not,
// is not a TU-local entity and naming the function is not an exposure.  An
// internal-linkage entity named there still is
// (module-contract-lambda-exposure.cpp).

//--- noninline.cppm
// expected-no-diagnostics
export module M;
export int f(int x) pre([x] { return x > 0; }());
export int g(int x) pre([x] { return x > 0; }()) { return x; }

//--- inline.cppm
// expected-no-diagnostics
export module N;
export inline int h(int x) pre([x] { return x > 0; }()) { return x; }

//--- h.h
inline int k(int x) pre([x] { return x > 0; }()) { return x; }

//--- gmf.cppm
// expected-no-diagnostics
module;
#include "h.h"
export module G;
export using ::k;
export inline int u(int x) { return k(x); }
