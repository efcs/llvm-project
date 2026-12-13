// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=enforce -Wno-braced-scalar-init -fsyntax-only -verify=expected,term -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=quick_enforce -Wno-braced-scalar-init -fsyntax-only -verify=expected,term -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=observe -Wno-braced-scalar-init -fsyntax-only -verify=expected,obs -verify-ignore-unexpected=note %s

// The narrowing check of a braced initializer judges a source whose only
// non-constant part is a contract predicate as a constant: its value decides
// whether the conversion narrows, and the contract violation -- a predicate that
// is not constant, or is false -- is diagnosed as for an array bound, an error
// under a terminating semantic (term-) and a warning under observe (obs-),
// once.  A value that does not fit is a narrowing error as well.  A
// conversion that cannot narrow (the same type, widening, an int list, an
// aggregate's int and long members, float to double) needs nothing from the
// value and is not diagnosed where the construct is not manifestly
// constant-evaluated; where it is, the construct's own evaluation reports, and
// a construct whose source the narrowing check evaluated too still reports
// once.  Under a terminating semantic such a construct also gives its own
// error (the constexpr variable, the template argument, the constant
// initialization of the const and static locals).  Each case has a callee of
// its own, so -verify checks that each is reported exactly once.
// braced-init-narrowing-contract-codegen.cpp compiles this file through code
// generation, whose folds are not manifestly constant-evaluated and report
// nothing.  Runnable/braced-init-narrowing-contract-run.cpp runs the observe
// case.




namespace std {
template <class E> class initializer_list {
  const E *b;
  decltype(sizeof 0) n;
  constexpr initializer_list(const E *b, decltype(sizeof 0) n) : b(b), n(n) {}

public:
  constexpr initializer_list() : b(nullptr), n(0) {}
  constexpr decltype(sizeof 0) size() const { return n; }
};
} // namespace std

struct R {
  int n;
};

// Not constant: the predicate reads r.n.
constexpr int nc_fits(const R &r, int o) pre(o < r.n) { return o; }         // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int nc_nofit(const R &r, int o) pre(o < r.n) { return o + 1000; } // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int nc_float(const R &r, int o) pre(o < r.n) { return o; }        // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int nc_ret(const R &r, int o) pre(o < r.n) { return o; }          // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int nc_cast(const R &r, int o) pre(o < r.n) { return o; }         // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int nc_const(const R &r, int o) pre(o < r.n) { return o; }        // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int nc_static(const R &r, int o) pre(o < r.n) { return o; }       // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int nc_cannot(const R &r, int o) pre(o < r.n) { return o; }
constexpr float nc_widen(const R &r, int o) pre(o < r.n) { return o; }

// False.
constexpr int f_fits(int o) pre(o < 1) { return o; }             // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_nofit(int o) pre(o < 1) { return o + 1000; }     // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_cannot(int o) pre(o < 1) { return o; }
constexpr int f_mce(int o) pre(o < 1) { return o; }              // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_mce_cannot(int o) pre(o < 1) { return o; }       // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_targ(int o) pre(o < 1) { return o; }             // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}

struct A {
  int i;
  long l;
};
template <char N> struct X {};

// Fits.
char nc_fits_1(const R &r) { char x{nc_fits(r, 0)}; return x; }
char f_fits_1() { char x{f_fits(5)}; return x; }

// Does not fit.
char nc_nofit_1(const R &r) { char x{nc_nofit(r, 0)}; return x; } // expected-error {{constant expression evaluates to 1000 which cannot be narrowed to type 'char'}}
char f_nofit_1() { char x{f_nofit(5)}; return x; }                // expected-error {{constant expression evaluates to 1005 which cannot be narrowed to type 'char'}}

// int to float can narrow; float to double cannot.
float nc_float_1(const R &r) { float x{nc_float(r, 0)}; return x; }
double nc_widen_1(const R &r) { double x{nc_widen(r, 0)}; return x; }

// A return statement's and a functional cast's braced initializers.
char nc_ret_1(const R &r) { return {nc_ret(r, 0)}; }
int nc_cast_1(const R &r) { return char{nc_cast(r, 0)}; }

// Cannot narrow: the same type, widening, an int list, an aggregate.
long nc_cannot_1(const R &r) {
  int i{nc_cannot(r, 0)};
  long l{nc_cannot(r, 0)};
  std::initializer_list<int> li{nc_cannot(r, 0)};
  A a{nc_cannot(r, 0), nc_cannot(r, 0)};
  return i + l + li.size() + a.i + a.l;
}

long f_cannot_1() {
  int i{f_cannot(5)};
  long l{f_cannot(5)};
  std::initializer_list<int> li{f_cannot(5)};
  A a{f_cannot(5), f_cannot(5)};
  return i + l + li.size() + a.i + a.l;
}

// Manifestly constant-evaluated: the construct's own evaluation reaches the
// same call as the narrowing check (not for mce_cannot, whose conversion
// cannot narrow).
constexpr char mce{f_mce(5)};                // term-error {{constexpr variable 'mce' must be initialized by a constant expression}}
constexpr long mce_cannot{f_mce_cannot(5)};  // term-error {{constexpr variable 'mce_cannot' must be initialized by a constant expression}}
X<char{f_targ(6)}> targ;                     // term-error {{non-type template argument is not a constant expression}}
int nc_const_1(const R &r) { const char x{nc_const(r, 0)}; return x; }    // term-error {{initialization of constant-initialized variable failed}}
int nc_static_1(const R &r) { static char x{nc_static(r, 0)}; return x; } // term-error {{initialization of constant-initialized variable failed}}

// Not constant for another reason: no contract diagnostic, and narrowing.
char other(int k) { char x{nc_fits(R{k}, k)}; return x; } // expected-error {{non-constant-expression cannot be narrowed from type 'int' to 'char' in initializer list}}

// An array bound, not a braced initializer, for comparison.
constexpr int f_bound(int o) pre(o < 1) { return o; } // term-error {{contract failed during execution of constexpr function}} obs-warning {{contract failed during execution of constexpr function}}
int bound() { char a[f_bound(7)]; return sizeof a; }
