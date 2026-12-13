// The contracts feature-test macro is defined with -fcontracts, at C++26 and
// at the next standard, with at least P2900's value, 202502L; papers adopted
// later raise it.  Without -fcontracts it is not defined.
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++2d -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify -DOFF %s
// expected-no-diagnostics

#ifdef OFF
#ifdef __cpp_contracts
#error "__cpp_contracts must not be defined without -fcontracts"
#endif
#else
#if !defined(__cpp_contracts)
#error "__cpp_contracts must be defined with -fcontracts"
#endif
static_assert(__cpp_contracts >= 202502L, "unexpected __cpp_contracts value");
#endif
