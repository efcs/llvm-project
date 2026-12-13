// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A function declared through a function type alias, a typedef, decltype or
// typeof may carry function contract specifiers: the declarator declares a
// function ([dcl.decl.general], [class.mem.general]), and P2900R14 says so
// explicitly.  Only the
// alias itself cannot carry them (contract-on-function-typedef.cpp), nor can
// a declarator that does not declare a function
// (contract-declarator-positions.cpp).  Such a declaration names no
// parameters, so its predicates can name only other entities and the result.
// Redeclarations are contract-on-function-type-alias-redecl.cpp, constant
// evaluation contract-on-function-type-alias-constexpr.cpp.

// expected-no-diagnostics

using ft = int(int);
typedef int ftd(int);
bool ok();

ft f post(r : r != 0);
ftd g pre(ok());
struct S {
  ft m pre(ok()) post(r : r > 0);
  static ft sm pre(ok());
  friend ft fr pre(ok());
  // The predicate is a complete-class context, as for any member function.
  ft later pre(member_declared_later());
  static bool member_declared_later();
};

int h(int);
decltype(h) h2 pre(ok());
__typeof__(h) h3 pre(ok());
ft (parenthesized) pre(ok());
ft two_a pre(ok()), two_b post(r : r > 0);

// A block-scope declaration.
void local() {
  ft lf pre(ok());
}

// A const member function through an abominable function type, whose
// predicate names a member.
using cmf = int() const;
struct T {
  int v;
  cmf get post(r : r == v);
};
