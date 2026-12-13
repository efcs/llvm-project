// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fsyntax-only \
// RUN:   -verify %s
// expected-no-diagnostics

// A template's contracts are substituted when it is odr-used, not only when
// its definition is instantiated -- here for a virtual member, whose P3097
// interface contracts are the ones a call checks.  The non-virtual cases are
// contract-instantiate-on-use.cpp; a capturing postcondition is
// p3098-contract-instantiate-on-use.cpp.
//
// This is what InstantiateFunctionContractsOnUse is for.  Deferring
// contract substitution to the instantiation of the definition would leave
// a function that is never defined with its contracts never substituted at
// all, and its P3097 interface wrapper would then walk a still-dependent
// predicate.  A virtual member is the case where that matters most: a call
// checks the interface contracts of a function whose definition may never
// be instantiated.
//
// `pre(true)` would not be a regression test for it: a predicate that is
// already a constant needs no substitution to be usable, which is how such a
// defect stays hidden.  Every predicate below contains something substitution
// has to rewrite.
//
// P3595 caller-side checking of a declared-only function template, or of a
// declared-only member of a class template, would also read contracts
// that are only substituted on use.  Clang accepts caller-side
// configuration but does not implement caller-side checking (see
// p3595-caller-unimplemented-warn.cpp), so nothing here ever reads a
// declared-only template's contracts and those shapes are not
// constructible.

int f();

//===----------------------------------------------------------------------===//
// A pure virtual in a class template, predicate containing a call.  Its
// definition is never instantiated, so on-use instantiation is the only thing
// that will ever substitute its interface contracts.
//===----------------------------------------------------------------------===//

template <class T> struct PureCall {
  virtual void g() pre(f() == 0) = 0;
};

struct ConcreteCall : PureCall<int> {
  void g() override {}
};

void use_pure_call(PureCall<int> &a) { a.g(); }

//===----------------------------------------------------------------------===//
// The same with a type-dependent predicate, which can fail in a different
// way -- so a fix that only quietened the first case would leave this
// standing.
//===----------------------------------------------------------------------===//

template <class T> struct PureDependent {
  virtual void g() pre(sizeof(T) == 4) = 0;
};

struct ConcreteDependent : PureDependent<int> {
  void g() override {}
};

void use_pure_dependent(PureDependent<int> &a) { a.g(); }

//===----------------------------------------------------------------------===//
// Control: a predicate that is already a constant needs no substitution.  Kept
// so that narrowing the behaviour to "only when dependent" still leaves this
// passing rather than silently changing which cases are covered.
//===----------------------------------------------------------------------===//

template <class T> struct PureConstant {
  virtual void g() pre(true) = 0;
};

struct ConcreteConstant : PureConstant<int> {
  void g() override {}
};

void use_pure_constant(PureConstant<int> &a) { a.g(); }

//===----------------------------------------------------------------------===//
// Control: a virtual that IS defined.  Its contracts are substituted when the
// definition instantiates, so the on-use pass must be a no-op rather than
// substituting a second time.
//===----------------------------------------------------------------------===//

template <class T> struct Defined {
  virtual void g() pre(f() == 0) {}
};

void use_defined(Defined<int> &d) { d.g(); }
