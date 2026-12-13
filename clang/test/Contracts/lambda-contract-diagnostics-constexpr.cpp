// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify %s -fcontracts

// A lambda's own contracts, naming its captures, evaluated during constant
// evaluation (lambda-contract-diagnostics.cpp).

namespace test_one {
constexpr void f() {
  constexpr int z = 42;
  constexpr int zz = 101;
  constexpr auto y = [=, yyy=z, z=z](int x)
    -> int
            pre(x == 1)
            post(r : r == 2) // expected-error {{contract failed during execution of constexpr function}}
            pre(z == 42 && yyy == 42)
            { ((void)z); ((void)yyy); return 1; };
  static_assert(y(1)); // expected-error {{static assertion expression is not an integral constant expression}}
  // expected-note@-1 {{in call to 'y.operator()(1)'}}
}

}
