// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// A template's contracts are substituted when it is odr-used, not only when
// its definition is instantiated.
//
// This is what InstantiateFunctionContractsOnUse is for.  Deferring contract
// substitution to the instantiation of the definition
// leaves a function that is never defined with its contracts never
// substituted at all.  Every predicate below contains something substitution
// has to rewrite: `pre(true)` would not be a regression test for it, since a
// predicate that is already a constant needs no substitution to be usable,
// which is how such a defect stays hidden.
//
// Every predicate below is accepted.

int f();

//===----------------------------------------------------------------------===//
// A member of a class template that is declared and never defined, its
// predicate containing a call: on-use instantiation is the only thing that
// will ever substitute its contracts.
//===----------------------------------------------------------------------===//

template <class T> struct DeclaredCall {
  void g() pre(f() == 0);
};

void use_declared_call(DeclaredCall<int> &a) { a.g(); }

//===----------------------------------------------------------------------===//
// The same with a type-dependent predicate.
//===----------------------------------------------------------------------===//

template <class T> struct DeclaredDependent {
  void g() pre(sizeof(T) == 4);
};

void use_declared_dependent(DeclaredDependent<int> &a) { a.g(); }

//===----------------------------------------------------------------------===//
// A function template that is declared and never defined.
//===----------------------------------------------------------------------===//

template <class T> T declared_template(const T x) pre(x == T{} || f() == 0)
    post(r : r == x);

int use_declared_template() { return declared_template(1); }

//===----------------------------------------------------------------------===//
// Control: a predicate that is already a constant needs no substitution.
//===----------------------------------------------------------------------===//

template <class T> struct DeclaredConstant {
  void g() pre(true);
};

void use_declared_constant(DeclaredConstant<int> &a) { a.g(); }

//===----------------------------------------------------------------------===//
// Control: a member that IS defined.  Its contracts are substituted when the
// definition instantiates, so the on-use pass must be a no-op rather than
// substituting a second time.
//===----------------------------------------------------------------------===//

template <class T> struct Defined {
  void g() pre(f() == 0) {}
};

void use_defined(Defined<int> &d) { d.g(); }
