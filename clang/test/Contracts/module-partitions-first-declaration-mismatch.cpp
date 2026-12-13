// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/a.cppm -emit-module-interface -o %t/p-a.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/b.cppm -emit-module-interface -o %t/p-b.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fprebuilt-module-path=%t %t/p.cppm -emit-module-interface -o %t/p.pcm -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts -fprebuilt-module-path=%t %t/use.cpp -fsyntax-only -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts -fprebuilt-module-path=%t %t/c.cppm -emit-module-interface -o %t/p-c.pcm -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts -fprebuilt-module-path=%t %t/impl.cpp -fsyntax-only -verify

// [dcl.contract.func]: first declarations of a function in different
// translation units have the same function contract specifiers (no
// diagnostic required), and a declaration that is not a first declaration
// has none or the same as a first declaration reachable from it (a
// diagnostic required when it is attached to a named module).  Two
// partitions that each declare the functions first are compared where the
// declarations meet -- in an importer that uses them -- and renamed
// parameters, template parameters and result names are the same.  A
// partition or an implementation unit that redeclares a function declared in
// a partition it imports is checked against that declaration.  A first
// declaration without contracts beside one with contracts is not diagnosed
// (no diagnostic is required).

//--- a.cppm
export module p:a;
export int pred(int x) pre(x > 0);
export int missing(int x) pre(x > 0);
export int count(int x) pre(x > 0);
export int kind(const int x) pre(x > 0);
export int name(const int x) post(r : x > 0);
export int same(const int x) pre(x > 0) post(r : r > x);
export template <class T> T tsame(T x) pre(x > T{});
export int omitted(int x) pre(x > 0);
export int redecl(int x) pre(x > 0);

//--- b.cppm
export module p:b;
export int pred(int x) pre(x > 1);
export int missing(int x);
export int count(int x) pre(x > 0) pre(x > 1);
export int kind(const int x) post(x > 0);
export int name(const int x) post(x > 0);
export int same(const int y) pre(y > 0) post(s : s > y);
export template <class U> U tsame(U y) pre(y > U{});
export int omitted(int x) pre(x > 0);
export int redecl(int x) pre(x > 0);

//--- p.cppm
// expected-no-diagnostics
export module p;
export import :a;
export import :b;

//--- use.cpp
import p;
int main() {
  return pred(1) + missing(1) + count(1) + kind(1) + name(1) +
         same(1) + tsame(1) + omitted(1) + redecl(1);
}
// expected-error@b.cppm:2 {{function redeclaration differs in contract specifier sequence}}
// expected-note@b.cppm:2 {{in contract specified here}}
// expected-note@a.cppm:2 {{contract previously specified with a non-equivalent condition}}
// expected-error@b.cppm:4 {{function redeclaration differs in contract specifier sequence}}
// expected-note@a.cppm:4 {{previously declared with fewer contracts here (1 vs 2)}}
// expected-error@b.cppm:5 {{function redeclaration differs in contract specifier sequence}}
// expected-note@b.cppm:5 {{in contract specified here}}
// expected-note@a.cppm:5 {{contract previously specified as 'pre'}}
// expected-error@b.cppm:6 {{function redeclaration differs in contract specifier sequence}}
// expected-note@b.cppm:6 {{in contract specified here}}
// expected-note@a.cppm:6 {{contract previously specified with result name}}

//--- c.cppm
export module p:c;
import :a;
int same(const int y) pre(y > 0) post(s : s > y);
int omitted(int x);
int redecl(int x) pre(x > 1); // expected-error {{function redeclaration differs in contract specifier sequence}}
// expected-note@-1 {{in contract specified here}}
// expected-note@a.cppm:10 {{contract previously specified with a non-equivalent condition}}
int missing(int x);
int count(int x) pre(x > 0) pre(x > 1); // expected-error {{function redeclaration differs in contract specifier sequence}}
// expected-note@a.cppm:4 {{previously declared with fewer contracts here (1 vs 2)}}

//--- impl.cpp
module p;
int same(const int z) pre(z > 0) post(t : t > z) { return z + 1; }
int omitted(int x) { return x; }
int redecl(int x) pre(x > 2) { return x; } // expected-error {{function redeclaration differs in contract specifier sequence}}
// expected-note@-1 {{in contract specified here}}
// expected-note@a.cppm:10 {{contract previously specified with a non-equivalent condition}}
// expected-error@b.cppm:* 0+ {{function redeclaration differs in contract specifier sequence}}
// expected-note@b.cppm:* 0+ {{in contract specified here}}
// expected-note@a.cppm:* 0+ {{previously}}
