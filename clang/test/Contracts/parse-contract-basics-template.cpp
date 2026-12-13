// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify %s -fcontracts

// An instantiated predicate is contextually converted to bool, in a
// precondition and in a contract_assert alike (parse-contract-basics.cpp).

struct ImpBC {
  operator bool() const;
};

struct NoBool {
};

namespace TestConv {
template<class T>
void foo()
pre(T{}) { // expected-error {{'NoBool' is not contextually convertible to 'bool'}}
  contract_assert(T{}); // expected-error {{'NoBool' is not contextually convertible to 'bool'}}
}

template void foo<int>();
template void foo<ImpBC>();
template void foo<NoBool>(); // expected-note {{requested here}}
} // end namespace TestConv
