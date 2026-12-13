// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// An id-expression naming an object declared outside a contract assertion
// or a reference declared there is const in the predicate
// ([expr.prim.id.unqual]).  The constness is part of the expression's type
// before overload resolution, so it picks the const overload; it does not
// reach through a pointer; and it belongs to the predicate, not to functions
// and classes the predicate instantiates or to the constraints it checks.

bool check(int &) = delete;
bool check(const int &);

void picks_const(int x) pre(check(x)) {
  check(x); // expected-error {{call to deleted function 'check'}}
  // expected-note@-5 {{candidate function has been explicitly deleted}}
  // expected-note@-5 {{candidate function}}
}

struct Overload {
  bool select() = delete;
  bool select() const { return true; }
};
void overload(Overload value) pre(value.select());

// Through indirection the pointee keeps its type.
struct Node { int m; };
void through_pointer(int *p) pre((*p = 1, true)) pre(++p[0] > 0);
void through_member(Node *n) pre(++n->m > 0);
void through_reference(int &r) pre(++r > 0); // expected-error {{cannot assign to variable 'r' because it is considered 'const' inside of a contract}}
void by_value(int x) pre(++x > 0); // expected-error {{cannot assign to variable 'x' because it is considered 'const' inside of a contract}}

// A function template instantiated from a predicate may modify its own
// parameters and locals.
template <typename T> auto positive_after_increment(T value) {
  ++value;
  return value > 0;
}
void instantiates(int x) pre(positive_after_increment(x));

template <typename T> struct MutableIterator {
  T value;
  constexpr MutableIterator &operator++() {
    ++value;
    return *this;
  }
};
template <typename T> constexpr bool advance_copy(T value) {
  ++value;
  return true;
}
void member_function_template_instantiation(int value)
    pre(advance_copy(MutableIterator<int>{value}));

// A constraint checked for a call in a predicate sees its own parameters as
// declared.
struct ConstraintValue {};
template <typename T>
concept SelfAssignable = requires(T lhs, T rhs) { lhs = rhs; };
template <SelfAssignable T> bool accepts_self_assignable(T) { return true; }
void constraint_instantiation(ConstraintValue value)
    pre(accepts_self_assignable(value));

// `this` is a pointer to const in the predicate of a member of a class
// template too, when the predicate is instantiated.
template <typename T> struct ThisOverload {
  void erase() pre(begin() != nullptr) {}
  const T *begin() const { return nullptr; }
  T *begin() = delete;
};
void instantiate_this_overload() {
  ThisOverload<int> value;
  value.erase();
}

// A specialization requested while its primary class template is still being
// defined uses the complete overload set.
template <typename T> struct EarlyThisOverload;
using EarlyThisOverloadInt = EarlyThisOverload<int>;
template <typename T> struct EarlyThisOverload {
  static EarlyThisOverloadInt force(EarlyThisOverloadInt value) {
    return value;
  }
  using iterator = T *;
  iterator erase(iterator first, iterator last) pre(first >= begin())
      pre(last <= end()) {
    return first;
  }
  const T *begin() const { return nullptr; }
  const T *end() const { return nullptr; }
  T *begin() = delete;
  T *end() = delete;
};
void instantiate_early(EarlyThisOverloadInt v) { v.erase(nullptr, nullptr); }
