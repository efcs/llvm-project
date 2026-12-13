// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface %t/lambda.cppm -o %t/lambda.pcm 2>&1 | FileCheck %t/lambda.cppm
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface %t/static.cppm -o %t/static.pcm 2>&1 | FileCheck %t/static.cppm

// [basic.link] ignores only the function-body of a non-inline function when
// deciding whether a declaration exposes a TU-local entity, and a function
// contract specifier is not part of it.  So an exported non-inline function
// whose contract names an internal-linkage function, directly or in the body
// of a lambda there, exposes a TU-local entity, and Clang's
// -WTU-local-entity-exposure says so, as it does for the same entity in an
// inline function's body.  The lambda itself is no exposure
// (module-contract-lambda-not-exposure.cpp).

//--- lambda.cppm
// CHECK: {{(warning|error): .*[Ee]xpos}}
export module M;
static int s() { return 1; }
export int f(int x) pre([x] { return x > s(); }());
export int g(int x) pre([x] { return x > s(); }()) { return x; }

//--- static.cppm
// CHECK: {{(warning|error): .*[Ee]xpos}}
export module N;
static int s() { return 1; }
export int p(int x) pre(s() > 0);
export int q(int x) post(s() > 0) { return x; }
