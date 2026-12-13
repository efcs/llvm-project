// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fexperimental-new-constant-interpreter -fsyntax-only -verify %s

// The specifiers of a function first declared through a function type alias
// are evaluated when the function is called in a constant expression,
// through the definition, which names the parameter the owning declaration
// does not.

using cft = int(int);
constexpr cft cf post(r : r > 0); constexpr int cf(int x) { return x; } // expected-error {{contract failed during execution of constexpr function}}
static_assert(cf(1) == 1);
constexpr int cf_bad = cf(0); // expected-error {{constexpr variable 'cf_bad' must be initialized by a constant expression}} expected-note {{in call to 'cf(0)'}}

using cmf = int() const;
struct T {
  int v;
  constexpr cmf get post(r : r == v);
};
constexpr int T::get() const { return v; }
static_assert(T{3}.get() == 3);
