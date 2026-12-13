// RUN: %clang_cc1 -std=c++26 -fcontracts -fno-recovery-ast -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// As contract-assert-no-recovery-ast.cpp, on a lambda's own declarator: a
// contract assertion whose predicate fails to parse is kept as an invalid
// assertion with a non-null condition, with recovery AST or without, and the
// error alone is reported.

auto l = [](int x) pre(x > ) { contract_assert(x < ); }; // expected-error 2 {{expected expression}}
