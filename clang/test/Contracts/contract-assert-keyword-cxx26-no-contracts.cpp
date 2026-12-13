// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify %s
// RUN: %clang -std=c++26 -fno-contracts -fsyntax-only -Xclang -verify %s
// RUN: %clang_cc1 -std=c++23 -fsyntax-only -verify=cxx23 %s

// contract_assert is a keyword in C++26 and later whether or not contracts
// are enabled, so it cannot
// name anything.  With contracts disabled an assertion statement is diagnosed
// once ("requires '-fcontracts'") rather than parsed as a call to an
// undeclared function.  pre and post stay identifiers with special meaning,
// free to name things.  Before C++26 without -fcontracts, contract_assert is
// an ordinary identifier.  With -fcontracts in an earlier mode it is a keyword
// too: contract-assert-keyword-cxx98-fcontracts.cpp.

int contract_assert = 1; // expected-error {{expected unqualified-id}}

void f(int x) {
  contract_assert(x > 0); // expected-error {{'contract_assert' requires '-fcontracts'}}
  // cxx23-error@-1 {{called object type 'int' is not a function or function pointer}}
}

int pre = 1, post = 2;
void g(int pre, int post);

// Recovery: the rest of the file is still parsed.
int after = "x"; // expected-error {{cannot initialize a variable of type 'int' with an lvalue of type 'const char[2]'}}
// cxx23-error@-1 {{cannot initialize a variable of type 'int' with an lvalue of type 'const char[2]'}}
