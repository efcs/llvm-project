// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// When a declaration leaves unnamed a parameter that a postcondition on
// another declaration odr-uses, and does not declare it const, the error
// names the parameter as the postcondition does (never as
// "parameter (null)"), for a later declaration of a function and for the
// definition of a function template.
//
// For the function the error is on the redeclaration, with a note at
// the postcondition's use; for the template it is on the postcondition,
// with a note at the parameter the definition leaves unnamed.

void r(const int b) post(b > 0); // expected-note {{odr-used in a postcondition here}}
void r(int);                     // expected-error {{parameter 'b' referenced in contract postcondition must be declared const}}

template <class T> void t(const T b) post(b > 0); // expected-error {{parameter 'b' referenced in contract postcondition must be declared const}}
template <class T> void t(T) {}  // expected-note {{parameter of type 'int' is declared here}}
template void t<int>(int);       // expected-note {{in instantiation of function template specialization 't<int>' requested here}}
