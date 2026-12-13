// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// [dcl.contract.func]: two contract specifier sequences are the same if
// their assertions are the same in the same order.  A result name is
// introduced by each declaration, like a parameter name, so renaming it on
// a redeclaration is fine; swapping a precondition and a postcondition is
// not.

int renamed_result() post(first : first > 0);
int renamed_result() post(second : second > 0);
int renamed_result() post(third : third > 0) { return 1; }

int reordered_contracts(const int x) pre(x > 0) post(r : r >= x);
// expected-note@-1 {{contract previously specified as 'pre'}}
int reordered_contracts(const int x) post(r : r >= x) pre(x > 0);
// expected-error@-1 {{function redeclaration differs in contract specifier sequence}}
// expected-note@-2 {{in contract specified here}}

int reordered_pres(const int x) pre(x > 0) pre(x < 100);
// expected-note@-1 {{contract previously specified with a non-equivalent condition}}
int reordered_pres(const int x) pre(x < 100) pre(x > 0);
// expected-error@-1 {{function redeclaration differs in contract specifier sequence}}
// expected-note@-2 {{in contract specified here}}
