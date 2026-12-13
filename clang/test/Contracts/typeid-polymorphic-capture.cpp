// RUN: %clang_cc1 -std=c++20 -fsyntax-only -verify %s

// typeid of a glvalue of polymorphic class type evaluates its operand, so
// naming a local variable or parameter there odr-uses it, and a lambda with
// no capture-default must capture it ([expr.prim.lambda.capture]/7 captures
// regardless of typeid).  A non-polymorphic operand is unevaluated.  No
// contracts are involved; the same rule makes typeid of a by-value
// polymorphic parameter in a postcondition an odr-use of it.
//
// The polymorphic operands must be captured; the non-polymorphic one and
// the captured reference are accepted.

namespace std { class type_info; }

struct B { virtual ~B(); };
struct N { };

void f(B x) { // expected-note {{declared here}}
  auto l = [] { return &typeid(x); }; // expected-error {{variable 'x' cannot be implicitly captured in a lambda with no capture-default specified}} \
                                      // expected-note {{lambda expression begins here}} expected-note 4 {{capture}}
}

void g() {
  B y; // expected-note {{declared here}}
  auto l = [] { return &typeid(y); }; // expected-error {{variable 'y' cannot be implicitly captured in a lambda with no capture-default specified}} \
                                      // expected-note {{lambda expression begins here}} expected-note 4 {{capture}}
}

void h(N z, B &r) {
  auto l = [] { return &typeid(z); };   // ok, unevaluated
  auto m = [&] { return &typeid(r); };  // ok, captured
}
