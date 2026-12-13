// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// An explicit specialization of a member template of a class template
// specialization whose definition omits its contracts keeps its
// declaration's, in terms of its own parameters: constant evaluation checks
// them (explicit-spec-member-template-contracts.cpp).



// A definition without contracts keeps the declaration's, in terms of its
// own parameters.
template<typename T>
struct B {
  template<typename P> constexpr int g(T t, P) pre(t > 0) { return 0; }
};
template<>
template<typename Q>
constexpr int B<int>::g(int a, Q) pre(a > 3); // expected-error {{contract failed during execution of constexpr function}}
template<>
template<typename Q>
constexpr int B<int>::g(int b, Q) { return b; }
static_assert(B<int>{}.g(4, 0) == 4);
constexpr int bad = B<int>{}.g(2, 0); // expected-error {{constexpr variable 'bad' must be initialized by a constant expression}} expected-note {{in call to}}
