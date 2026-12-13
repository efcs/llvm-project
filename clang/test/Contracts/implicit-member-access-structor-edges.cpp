// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// [expr.prim.id.general], [over.call.func]: an unqualified name of a
// non-static member in a constructor's precondition or a destructor's
// postcondition forms an implicit (*this).m access to an object that is not
// within its lifetime, which is ill-formed.  The edges: an unevaluated
// operand, an explicit `this->` or `(*this).`, a static member, a qualified
// name (still an implicit access), a member function call, the body of a
// lambda in the predicate (with `this` or `*this` captured), a local class
// in such a lambda (not the object under construction), a member of a class
// template, and a member named through a using-declaration from a dependent
// base class.

struct S {
  bool fc() const;
  bool k;
  static bool sk;
  static bool sf();

  S(char) pre(sizeof(this->k) > 0) pre(sizeof(k) > 0) pre(sk) pre(sf())
      pre(S::sk) pre((*this).k);
  S(short) pre(S::k); // expected-error {{cannot access non-static member 'k' in the precondition of a constructor because no object is within its lifetime there}}
  S(unsigned) pre(fc()); // expected-error {{cannot access non-static member 'fc' in the precondition of a constructor because no object is within its lifetime there}}
  S(float) pre([this] { return k; }()); // expected-error {{cannot access non-static member 'k' in the precondition of a constructor because no object is within its lifetime there}}
  S(double) pre([*this] { return k; }()); // expected-error {{cannot access non-static member 'k' in the precondition of a constructor because no object is within its lifetime there}}
  S(bool) pre([this] { return this->k; }());
  S(const char *) pre([] {
    struct L {
      bool m;
      bool f() { return m; }
    };
    return L{true}.f();
  }());
  ~S() post(fc()); // expected-error {{cannot access non-static member 'fc' in the postcondition of a destructor because no object is within its lifetime there}}
};

template <class X> struct TS {
  X k;
  bool f() const;
  TS() pre(k); // expected-error {{cannot access non-static member 'k' in the precondition of a constructor because no object is within its lifetime there}}
  TS(int) pre(this->k);
  ~TS() post(f()); // expected-error {{cannot access non-static member 'f' in the postcondition of a destructor because no object is within its lifetime there}}
};

template <class X> struct Dep : X {
  using X::base_value;
  Dep() pre(base_value > 0); // expected-error {{cannot access non-static member 'base_value' in the precondition of a constructor because no object is within its lifetime there}}
  Dep(int) pre(this->base_value > 0) pre(sizeof(base_value) > 0);
  ~Dep() post(base_value > 0); // expected-error {{cannot access non-static member 'base_value' in the postcondition of a destructor because no object is within its lifetime there}}
};
struct B { int base_value; };
Dep<B> dep_inst(1);

// A deleted conversion to bool is diagnosed in a predicate like anywhere.
struct DeletedBool {
  explicit operator bool() const = delete; // expected-note 2 {{'operator bool' has been explicitly marked deleted here}}
};
int predicate_deleted_bool(DeletedBool x) pre(x); // expected-error {{attempt to use a deleted function}}
void contract_assert_deleted_bool(DeletedBool x) { contract_assert(x); } // expected-error {{attempt to use a deleted function}}
