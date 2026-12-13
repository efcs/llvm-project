// RUN: %clang_cc1 -fcontracts -std=c++26 -verify %s

// The examples of [dcl.contract.func] for the parameters a postcondition
// odr-uses: each must be const on every declaration.

int f(const int i) post(r : r == i); // expected-error {{must be declared const}}
int g(int i)  post(r : r == i); // expected-error 2 {{parameter 'i' referenced in contract postcondition must be declared const}}
// expected-note@-1 {{parameter of type 'int' is declared here}}
int f(int i)                    // expected-note {{parameter of type 'int' is declared here}}
{
  return i;
}
int g(int i) // expected-note {{parameter of type 'int' is declared here}}
{
  return i;
}
