// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A contract specifier belongs to a declarator that declares a function.
// That need not be one that writes a parameter list: a function declared
// through a function type alias or typedef -- `FAlias g_alias pre(true);` --
// is declared by its declarator all the same ([dcl.decl.general],
// [class.mem.general]), so it may carry
// contracts (contract-on-function-type-alias-declaration.cpp has the rest).
// What must be rejected is a declarator whose type merely involves a function
// type without declaring a function: a pointer or reference to one, a
// typedef, a parameter.
//
// contract-on-non-function.cpp covers the declarators with no function type
// anywhere -- data members, bit-fields.  The typedef-definition shape -- a
// contract inside the typedef declaration itself, `typedef int F(int)
// pre(true);` -- is contract-on-function-typedef.cpp.

using FAlias = int(int);
FAlias g_alias pre(true);

typedef int FTypedef(int);
FTypedef g_typedef pre(true);

// The same through a post specifier, so nothing depends on which keyword.
FAlias g_alias_post post(r : true);

// A member declared through a function type alias, which reaches the
// late-parsing path rather than the eager one.
struct S {
  FAlias m_alias pre(true);
};

// Declarators that name the function type without declaring a function.
FAlias *g_pointer pre(true); // expected-error {{'pre' can only appear on a function declaration}}
FAlias &g_reference pre(true) = g_alias; // expected-error {{'pre' can only appear on a function declaration}}
decltype((g_alias)) g_decltype_reference pre(true) = g_alias; // expected-error {{'pre' can only appear on a function declaration}}
typedef FAlias FAgain pre(true); // expected-error {{'pre' can only appear on a function declaration}}
struct U {
  FAlias *m_pointer pre(true); // expected-error {{'pre' can only appear on a function declaration}}
  typedef FAlias FMember pre(true); // expected-error {{'pre' can only appear on a function declaration}}
};

// A parameter whose type is a function type.  It decays to a pointer to
// function, so there is no function declarator to carry a contract, and the
// contract must not be silently dropped.
void takes_fn(int bar() pre(true)); // expected-error {{expected ')'}} expected-note {{to match this '('}}

// The well-formed counterpart of each, as controls: these declare functions
// by writing a parameter list, so the contract has a declarator to attach to.
int ok_free(int x) pre(x > 0);

struct T {
  int ok_member(int x) pre(x > 0);
};
