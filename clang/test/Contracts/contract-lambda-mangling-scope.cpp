// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A closure type in a function contract specifier (pre or post) is numbered
// within that specifier, apart from the function's body and its other
// specifiers, and encoded after the function as
//   Z <function encoding> Ec [<contract-specifier number>] _ <entity name>
// where the specifier number is omitted for the first specifier and is n-2
// for the nth, counting every specifier.  A contract_assert is part of the
// body.  Its members have vague linkage, whether or not the function is
// inline.

namespace std {
class type_info {
public:
  virtual ~type_info();
  bool operator!=(const type_info &) const;
};
} // namespace std

// (1) A lambda in a precondition, and its typeinfo.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1fiEc_NKUliE_clEi(
inline int f(int x) pre([](int q) { return q > 0; }(x)) { return x; }
// CHECK-DAG: @_ZTIZ2ftiEc_UliE_ = linkonce_odr
inline int ft(int x) pre(typeid([](int q) { return q > 0; }) != typeid(int)) {
  return x;
}

// (2) A lambda in the second specifier; the body's is numbered on its own.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f2iEc0_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f2iENKUliE_clEi(
inline int f2(int x)
  pre(x != 3)
  post(r: [](int q) { return q > 0; }(r))
{ return [](int q) { return q; }(x); }

// (3) contract_assert: the body's sequence.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1giENKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1giENKUliE0_clEi(
inline int g(int x) {
  contract_assert([](int q) { return q > 0; }(x));
  return [](int q) { return q; }(x);
}

// (4) Two lambdas with one signature in one specifier (not constant, so
// that their calls are emitted).
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1hiEc_NKUlvE_clEv(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1hiEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1hiEc_NKUlvE0_clEv(
extern bool flag;
inline int h(int x)
  pre([] { return flag; }() && [](int q) { return q > 0; }(x)
      && [] { return !flag; }() == false)
{ return x; }

// (5) Lambdas in two specifiers, with one without a lambda between them.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1kiEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1kiEc1_NKUliE_clEi(
inline int k(int x)
  pre([](int q) { return q > 0; }(x))
  pre(x < 100)
  post(r: [](int q) { return q > 0; }(r))
{ return x; }

// (6) A member function, a const member function, a constructor (encoded
// with the complete object constructor, C1).
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZN1S1gEiEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZNK1S1cEiEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZN1SC1EiEc_NKUliE_clEi(
struct S {
  int g(int x) pre([](int q) { return q > 0; }(x));
  int c(int x) const pre([](int q) { return q > 0; }(x));
  S(int x) pre([](int q) { return q > 0; }(x));
};
int S::g(int x) { return x; }
int S::c(int x) const { return x; }
S::S(int x) {}

// (7) A lambda in a lambda's own contract specifier.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1miENKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ1miENKUliE_clEiEc_NKUliE_clEi(
inline int m(int y) {
  auto l = [](int x) pre([](int q) { return q > 0; }(x)) { return x; };
  return l(y);
}

// (8) A deduced return type: the postcondition's lambda keeps the number it
// was given when it was parsed, when the predicate is rebuilt with the
// deduced type.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f1iEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f1iEc0_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2f1iENKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ3f1vvEc_NKUliE_clEi(
inline auto f1(int x)
  pre([](int q) { return q > 0; }(x))
  post(r: [](int q) { return q > 0; }(r))
{ return [](int q) { return q; }(x); }
inline auto f1v() post(r: [](int q) { return q > 0; }(r)) { return 1; }

// (9) Nested lambdas: one in a capture initializer shares the context and
// closes first; one in a lambda's body is local to that call operator.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1niEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1niEc_NKUliE0_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1niEc0_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ1niEc0_NKUliE_clEiENKUliE_clEi(
inline int n(int x)
  pre([g = [](int q) { return q; }](int v) { return g(v) > 0; }(x))
  pre([](int v) { return [](int w) { return w > 0; }(v); }(x))
{ return x; }

// A static local in a contract lambda's body, and its guard variable.
// CHECK-DAG: @_ZZZ2fsiEc_NKUlvE_clEvE1n = linkonce_odr
// CHECK-DAG: @_ZGVZZ2fsiEc_NKUlvE_clEvE1n = linkonce_odr
inline int fs(int x) pre([] { static int n = flag; return ++n > 0; }()) {
  return x;
}

// A contract closure type as a template argument.
// CHECK-DAG: define linkonce_odr {{.*}} @_Z4callIZ2fciEc_UliE_EbT_i(
template <class F> bool call(F fn, int v) { return fn(v); }
inline int fc(int x) pre(call([](int q) { return q > 0; }, x)) { return x; }

// (10) A function template: its instantiation numbers the lambdas of its
// specifiers within them, not in the body's sequence, also for a pack
// expansion, numbered as if expanded.
// CHECK-DAG: define weak_odr {{.*}} @_Z3posIiEbT_(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ3posIiEbT_Ec_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ3posIiEbT_ENKUliE_clEi(
template <class T> bool pos(T x) pre([](T q) { return q > 0; }(x))
{ return [](T q) { return q != 0; }(x); }
template bool pos<int>(int);
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1vIJilEEvDpT_Ec_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1vIJilEEvDpT_Ec_NKUllE_clEl(
template <class... T> void v(T... t) pre((... && [](T) { return true; }(t))) {}
template void v<int, long>(int, long);

// (12) A redeclaration that omits the contract: the first declaration's
// closure types are numbered, and the body's do not depend on them.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1riEc_NKUliE_clEi(
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ1riENKUliE_clEi(
inline int r(int x) pre([](int q) { return q > 0; }(x));
inline int r(int x) { return [](int q) { return q; }(x); }

// (13) A function that is not inline.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2nfiEc_NKUliE_clEi(
int nf(int x) pre([](int q) { return q > 0; }(x));
int nf(int x) { return x; }

// A block-scope declaration of a function may have function contract
// specifiers ([dcl.decl.general]); their closure types are the function's,
// not the enclosing function's.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZ2bhiEc_NKUliE_clEi(
inline int bg(int x) {
  int bh(int y) pre([](int q) { return q > 0; }(y));
  return bh(x) + [](int q) { return q; }(x);
}
int bh(int y) { return y; }

// An inherited constructor: the base constructor's closure type.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZN1BC1EiEc_NKUliE_clEi(
struct B {
  B(int x) pre([](int q) { return q > 0; }(x)) {}
};
struct D : B {
  using B::B;
};

// A generic lambda with a lambda in its own contract specifier: the
// specialization of its call operator template is the function.
// CHECK-DAG: define linkonce_odr {{.*}} @_ZZZ2gliENKUlT_E_clIiEEDaS_Ec_NKUliE_clEi(
inline int gl(int y) {
  auto l = [](auto x) pre([](int q) { return q > 0; }(x)) { return x; };
  return l(y);
}

int use(int a) {
  S s(a);
  D d(a);
  v(a, 1L);
  return f(a) + ft(a) + f2(a) + g(a) + h(a) + k(a) + s.g(a) + s.c(a) + m(a) +
         f1(a) + f1v() + n(a) + fs(a) + fc(a) + r(a) + nf(a) + bg(a) + gl(a);
}
