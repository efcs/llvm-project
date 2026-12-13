// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fexperimental-new-constant-interpreter -fsyntax-only -verify %s

// A definition that omits the contracts of its function's first declaration
// is given no copy of them: they stay with the first declaration, whose
// parameters constant evaluation maps to the definition's, by position,
// whatever either declaration calls them.  Both RUN lines share one set of
// expectations.

constexpr int renamed(const int x, const int w) pre(x > w) post(r : r > x); // expected-error 2{{contract failed during execution of constexpr function}}
constexpr int renamed(const int y, const int z) { return y + z; }
static_assert(renamed(2, 1) == 3);
constexpr int pre_bad = renamed(1, 2);   // expected-error {{constexpr variable 'pre_bad' must be initialized by a constant expression}} expected-note {{in call to 'renamed(1, 2)'}}
constexpr int post_bad = renamed(2, -1); // expected-error {{constexpr variable 'post_bad' must be initialized by a constant expression}} expected-note {{in call to 'renamed(2, -1)'}}

// The definition leaves the parameter unnamed.
constexpr int unnamed(const int x) pre(x > 0); // expected-error {{contract failed during execution of constexpr function}}
constexpr int unnamed(const int) { return 1; }
static_assert(unnamed(1) == 1);
constexpr int unnamed_bad = unnamed(0); // expected-error {{constexpr variable 'unnamed_bad' must be initialized by a constant expression}} expected-note {{in call to 'unnamed(0)'}}

// A reference parameter, and a member function defined outside its class
// whose predicate also names a member.
struct S {
  int m;
  constexpr int get(const int &x) const pre(x > m) post(r : r == x);
};
constexpr int S::get(const int &y) const { return y; }
static_assert(S{1}.get(2) == 2);

// A function template defined without the contracts: the instantiation's are
// substituted from the first declaration, with the instantiation's
// parameters.
template <class T> constexpr T twice(const T x) pre(x > 0) post(r : r != x); // expected-error {{contract failed during execution of constexpr function}}
template <class T> constexpr T twice(const T y) { return y + y; }
static_assert(twice(3) == 6);
constexpr int twice_bad = twice(-3); // expected-error {{constexpr variable 'twice_bad' must be initialized by a constant expression}} expected-note {{in call to 'twice<int>(-3)'}}
