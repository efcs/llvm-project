// RUN: %clang_cc1 -std=c++26 -fcontracts -Wno-deprecated-this-capture -fsyntax-only -verify %s
// RUN: not %clang_cc1 -std=c++26 -fcontracts -Wno-deprecated-this-capture -fsyntax-only -fdiagnostics-parseable-fixits %s 2>&1 | FileCheck %s

// Regression tests for capture-time tracking of contract-only implicit lambda
// captures ([expr.prim.lambda.capture]), exercising edge cases that AST-walk
// approaches get wrong:
//  1. Unrelated member access `o.y` must not suppress `'this'` diagnosis.
//  2. Unevaluated `sizeof(m)` (non-static member) must not suppress `'this'`.
//  3. Nested init-capture `[y = x]` outside a contract uses `x` outside the
//     contract (no error), while `[y = x]` inside a contract is contract-only.
//  4. Nested non-odr-used constants: `[=]` propagates outside-contract use to
//     enclosing `[=]`, while `[]` does not.
//  5. `if constexpr (false)` discarded branch must not suppress contract-only
//     capture diagnosis.
//  6. Pack indexing (`ts...[0]`) and generic lambda `FunctionParmPackExpr`.
//  7. Deterministic source-order diagnostics across multiple captures.
//  8. No ill-formed `[=, x]` or semantics-changing `[&, x]` FixIts emitted;
//     valid `, this` FixIt still emitted.

struct Other {
  int y = 1;
};

struct S {
  int m = 1;

  void test_unrelated_member_and_sizeof() {
    Other o;
    // 1. `o.y` does not capture `this`.
    auto l1 = [&] { // expected-error {{'this' is used only in contract assertions and must be captured explicitly}}
      // expected-note@-1 {{add 'this' to the capture list}}
      (void)o.y;
      contract_assert(m > 0); // expected-note {{capture of 'this' is required here}}
      // expected-note@-1 {{within contract context introduced here}}
    };
    (void)l1;

    // 2. Unevaluated `sizeof(m)` does not capture `this`.
    auto l2 = [=] { // expected-error {{'this' is used only in contract assertions and must be captured explicitly}}
      // expected-note@-1 {{add 'this' to the capture list}}
      (void)sizeof(m);
      contract_assert(m > 0); // expected-note {{capture of 'this' is required here}}
      // expected-note@-1 {{within contract context introduced here}}
    };
    (void)l2;
  }
};

// CHECK: fix-it:{{.*}}:{30:17-30:17}:", this"
// CHECK: fix-it:{{.*}}:{39:17-39:17}:", this"

// 3. Nested init-captures outside vs inside contract assertions.
void test_nested_init_capture(int x) {
  auto ok = [&] {
    contract_assert(x > 0);
    auto inner = [y = x] { return y; };
    return inner();
  };
  (void)ok;

  auto bad = [&] { // expected-error {{local entity 'x' is used only in contract assertions and must be captured explicitly}}
    // expected-note@-1 {{add 'x' to the capture list}}
    contract_assert([y = x] { return y > 0; }()); // expected-note {{capture of local entity 'x' is required here}}
    // expected-note@-1 {{within contract context introduced here}}
  };
  (void)bad;
}

// 4. Nested non-odr-used local constants (`[=]` vs `[]`).
void test_nested_non_odr_constants() {
  const int n = 5;
  auto ok_nested_default = [=] {
    contract_assert(n > 0);
    auto inner = [=] { return n; };
    return inner();
  };
  (void)ok_nested_default;

  auto bad_nested_empty = [=] { // expected-error {{local entity 'n' is used only in contract assertions and must be captured explicitly}}
    // expected-note@-1 {{add 'n' to the capture list}}
    contract_assert(n > 0); // expected-note {{capture of local entity 'n' is required here}}
    // expected-note@-1 {{within contract context introduced here}}
    auto inner = [] { return n; };
    return inner();
  };
  (void)bad_nested_empty;

  const int &r = n;
  auto bad_const_ref = [&] { // expected-error {{local entity 'r' is used only in contract assertions and must be captured explicitly}}
    // expected-note@-1 {{add 'r' to the capture list}}
    contract_assert(r > 0); // expected-note {{capture of local entity 'r' is required here}}
    // expected-note@-1 {{within contract context introduced here}}
  };
  (void)bad_const_ref;

  auto ok_const_ref = [&] {
    contract_assert(r > 0);
    return r;
  };
  (void)ok_const_ref;

  auto bad_generic_nondep = [=](auto u) { // expected-error {{local entity 'n' is used only in contract assertions and must be captured explicitly}}
    // expected-note@-1 {{add 'n' to the capture list}}
    contract_assert(n > 0); // expected-note {{capture of local entity 'n' is required here}}
    // expected-note@-1 {{within contract context introduced here}}
    return u;
  };
  (void)bad_generic_nondep(1);
}

// 5. `if constexpr (false)` discarded branch must not count as outside use.
template <bool B>
void test_if_constexpr(int x) {
  auto l = [=] { // expected-error {{local entity 'x' is used only in contract assertions and must be captured explicitly}}
    // expected-note@-1 {{add 'x' to the capture list}}
    if constexpr (B) {
      (void)x;
    }
    contract_assert(x > 0); // expected-note {{capture of local entity 'x' is required here}}
    // expected-note@-1 {{within contract context introduced here}}
  };
  (void)l;
}
template void test_if_constexpr<false>(int); // expected-note {{in instantiation of function template specialization 'test_if_constexpr<false>' requested here}}

// 6. Pack indexing (`ts...[0]`) and generic lambda pack usage.
template <typename... Ts>
void test_pack_indexing(Ts... ts) {
  auto bad = [=] { // expected-error 2 {{local entity 'ts' is used only in contract assertions and must be captured explicitly}}
    // expected-note@-1 2 {{add 'ts' to the capture list}}
    contract_assert(ts...[0] > 0); // expected-note 2 {{capture of local entity 'ts' is required here}}
    // expected-note@-1 2 {{within contract context introduced here}}
  };
  (void)bad;

  auto ok = [=] {
    contract_assert(ts...[0] > 0);
    return ts...[0];
  };
  (void)ok;
}
template void test_pack_indexing(int, int); // expected-note {{in instantiation of function template specialization 'test_pack_indexing<int, int>' requested here}}

// 7 & 8. Deterministic source-order diagnostics and no invalid `[=, a]` FixIt.
// CHECK: error: local entity 'a' is used only in contract assertions
// CHECK-NOT: fix-it:{{.*}}:", a"
// CHECK: error: local entity 'b' is used only in contract assertions
// CHECK-NOT: fix-it:{{.*}}:", b"
// CHECK-NOT: fix-it:{{.*}}:", x"
// CHECK-NOT: fix-it:{{.*}}:", n"
void test_deterministic_order_and_fixits(int a, int b) {
  auto l = [=] { // expected-error {{local entity 'a' is used only in contract assertions and must be captured explicitly}}
    // expected-error@-1 {{local entity 'b' is used only in contract assertions and must be captured explicitly}}
    // expected-note@-2 {{add 'a' to the capture list}}
    // expected-note@-3 {{add 'b' to the capture list}}
    contract_assert(a > 0); // expected-note {{capture of local entity 'a' is required here}}
    // expected-note@-1 {{within contract context introduced here}}
    contract_assert(b > 0); // expected-note {{capture of local entity 'b' is required here}}
    // expected-note@-1 {{within contract context introduced here}}
  };
  (void)l;
}
