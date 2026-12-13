// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify %s -fcontracts -Wno-unused-value

// A dependent discarded comma operand in a postcondition, in each shape
// where the operand's type may be unknown while the predicate is parsed.
//
// Each shape below -- a dependent member access, call, subscript or ?: --
// is one where a [dcl.contract.func]/7 walk that asks whether the
// discarded operand has void type must first establish that it has a
// type at all.  The predicate is type-dependent while parsed, since the
// result binding's type is auto until the return type is deduced, so an
// implementation may represent the operand with no type yet.
//
// Clang has never had this: its postcondition parameter check walks the
// finished predicate through the ordinary Expr hierarchy, where a dependent
// expression is still a typed node.  This file is a regression pin for that,
// and keeps the two suites answering the same questions -- see
// Sema/pr126897.cpp for the underlying odr-use rule.

struct Inner { int x; };

struct Plain {
  int id;
  int arr[4];
  Inner in;
  int get() const { return id; }
};

int use(Plain);
int use_scalar(int);

// The shapes at risk.  None names a parameter, so
// [dcl.contract.func]/7 has nothing to say and all are well-formed.

Plain member_access(int b) post(r : (r.id, true)) { return Plain{b}; }

Plain nested_member(int b) post(r : (r.in.x, true)) { return Plain{b}; }

Plain member_call(int b) post(r : (r.get(), true)) { return Plain{b}; }

Plain subscript(int b) post(r : (r.arr[0], true)) { return Plain{b}; }

Plain free_call(int b) post(r : (use(r), true)) { return Plain{b}; }

// A scalar result reaches the same dependent-call shape, which is what shows
// the class type is not the ingredient.
int scalar_call(int b) post(r : (use_scalar(r), true)) { return b; }

Plain *via_arrow(int b) post(r : (r->id, true)) { return nullptr; }

auto deduced_return(int b) post(r : (r.id, true)) { return Plain{b}; }

Plain declared_only(int b) post(r : (r.id, true));

// A ?: as the discarded operand.  Its condition is evaluated, so a non-const
// parameter named there is odr-used and must be diagnosed; a const one is fine.
Plain cond_const_param(int const b) post(r : (b ? r.id : r.in.x, true)) {
  return Plain{b};
}

Plain cond_plain_param(int b) post(r : (b ? r.id : r.in.x, true)) { // expected-error {{parameter 'b' referenced in contract postcondition must be declared const}} expected-note {{parameter of type 'int' is declared here}}
  return Plain{b};
}

// A lambda instantiated as part of a template, a separate code path for
// the same check.
template <class T> Plain in_template(T a) {
  auto inner = [](int b) post(r : (r.id, true)) { return Plain{b}; };
  return inner((int)a);
}
Plain instantiate_it() { return in_template(1); }

// Repeating a contract on both declarations of a member function is
// ill-formed, [dcl.contract.func]/6, and is diagnosed as such.
struct Redeclared {
  Plain f(int b); // expected-note {{previously declared without contracts here}}
};
Plain Redeclared::f(int b) post(r : (r.id, true)) { // expected-error {{method out-of-line definition differs in contract specifier sequence}}
  return Plain{b};
}

// CONTROLS -- well-formed.

int bare_scalar_result(int b) post(r : (r, true)) { return b; }
Plain bare_class_result(int b) post(r : (r, true)) { return Plain{b}; }

int scalar_arith(int b) post(r : (r + 0, true)) { return b; }
int scalar_negate(int b) post(r : (-r, true)) { return b; }
Plain member_arith(int b) post(r : (r.id + 0, true)) { return Plain{b}; }
Plain member_cast_void(int b) post(r : ((void)r.id, true)) { return Plain{b}; }

struct FirstDecl {
  Plain f(int b) post(r : (r.id, true));
  static Plain g(int b) post(r : (r.id, true));
};
Plain FirstDecl::f(int b) { return Plain{b}; }
Plain FirstDecl::g(int b) { return Plain{b}; }

// The odr-use rule itself must still land on both sides of the comma: a
// parameter that is the discarded operand's potential result is exempt, one
// that is an argument to a call there is not.
Plain exempt_param(int b) post(r : (b, r.id != 0)) { return Plain{b}; }

Plain odr_used_param(int b) post(r : (use_scalar(b), true)) { // expected-error {{parameter 'b' referenced in contract postcondition must be declared const}} expected-note {{parameter of type 'int' is declared here}}
  return Plain{b};
}
