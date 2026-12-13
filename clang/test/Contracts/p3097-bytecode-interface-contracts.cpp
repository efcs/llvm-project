// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fsyntax-only -verify -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/constexpr-virtual-interface-contracts.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fcontract-evaluation-semantic=enforce -fsyntax-only -verify -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %S/p3097-enforce-constexpr.cpp

// P3097 in constant evaluation, under both evaluators: a virtual call whose
// final overrider is another function checks the contracts of the function
// it names (the interface) around the overrider's call.  The bytecode
// interpreter does it by calling the interface's wrapper, which forwards
// every argument to the dispatching call, so the shapes here are the ones
// forwarding has to get right: a class-type result (returned through its
// storage) named by a postcondition, a void function with a reference
// parameter, class-type parameters, and a covariant result, adjusted before
// the interface's postcondition sees it.  The two tests of the tree
// evaluator are run under the interpreter as well.

struct S {
  int v;
};

struct B {
  constexpr virtual S make(int x) const post(r : r.v > 0) { return {x}; } // expected-error {{contract failed during execution of constexpr function}}
  constexpr virtual void set(int &out, int x) const pre(x != 0) { out = x; } // expected-error {{contract failed during execution of constexpr function}}
  constexpr virtual int sum(S a, S b) const pre(a.v + b.v > 0) { // expected-error {{contract failed during execution of constexpr function}}
    return a.v + b.v;
  }
  constexpr virtual const B *self() const post(r : r != nullptr) { // expected-error {{contract failed during execution of constexpr function}}
    return this;
  }
  constexpr virtual ~B() = default;
};

struct D : B {
  constexpr S make(int x) const override { return {x}; }
  constexpr void set(int &out, int x) const override { out = x + 1; }
  constexpr int sum(S a, S b) const override { return a.v * b.v; }
  constexpr const D *self() const override { return this; }
};

struct E : B {
  constexpr const E *self() const override { return nullptr; }
};

// The overriders run, with the arguments the call passed.
constexpr int make_ok() {
  D d;
  const B &b = d;
  return b.make(3).v;
}
static_assert(make_ok() == 3);

constexpr int set_ok() {
  D d;
  const B &b = d;
  int out = 0;
  b.set(out, 4);
  return out;
}
static_assert(set_ok() == 5);

constexpr int sum_ok() {
  D d;
  const B &b = d;
  return b.sum(S{2}, S{3});
}
static_assert(sum_ok() == 6);

constexpr bool self_ok() {
  D d;
  const B &b = d;
  return b.self() == &d;
}
static_assert(self_ok());

// Each violates only the interface's contract: the overriders have none.
constexpr int make_bad() {
  D d;
  const B &b = d;
  return b.make(-1).v;
}
constexpr int v1 = make_bad(); // expected-error {{must be initialized by a constant expression}}

constexpr int set_bad() {
  D d;
  const B &b = d;
  int out = 0;
  b.set(out, 0);
  return out;
}
constexpr int v2 = set_bad(); // expected-error {{must be initialized by a constant expression}}

constexpr int sum_bad() {
  D d;
  const B &b = d;
  return b.sum(S{-1}, S{0});
}
constexpr int v3 = sum_bad(); // expected-error {{must be initialized by a constant expression}}

constexpr bool self_bad() {
  E e;
  const B &b = e;
  return b.self() == nullptr;
}
constexpr bool v4 = self_bad(); // expected-error {{must be initialized by a constant expression}}
