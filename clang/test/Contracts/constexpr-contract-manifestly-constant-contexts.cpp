// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=ignore -verify=expected,ignore %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=observe -verify=expected,observe %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=enforce -verify=expected,terminating %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=quick_enforce -verify=expected,terminating %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=ignore -verify=expected,ignore %s -fexperimental-new-constant-interpreter
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=observe -verify=expected,observe %s -fexperimental-new-constant-interpreter
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=enforce -verify=expected,terminating %s -fexperimental-new-constant-interpreter
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=quick_enforce -verify=expected,terminating %s -fexperimental-new-constant-interpreter

// Every manifestly constant-evaluated context checks the contract assertions
// its evaluation reaches ([basic.contract.eval]): a static_assert, a
// non-type template argument, an enumerator, a bit-field width, a case
// label, a noexcept-specifier, an explicit-specifier, alignas, an
// if constexpr condition, a constexpr local, and a variable template's
// initializer.  The ignore semantic checks nothing, observe warns and the
// evaluation goes on, and a terminating semantic makes the constant
// expression ill-formed, in both constant evaluators.

// ignore-no-diagnostics

namespace contexts {
constexpr int f(int x) pre(x > 0) { return x + 1; } // #ctx
// observe-warning@#ctx 11 {{contract failed during execution of constexpr function}}

static_assert(f(0) == 1);
// terminating-error@-1 {{static assertion expression is not an integral constant expression}}
// terminating-error@#ctx {{contract failed during execution of constexpr function}}
// terminating-note@-3 {{in call to 'f(0)'}}

template <int N> struct X {};
X<f(0)> x;
// terminating-error@-1 {{non-type template argument is not a constant expression}}
// terminating-error@#ctx {{contract failed during execution of constexpr function}}
// terminating-note@-3 {{in call to 'f(0)'}}

enum E {
  e1 = f(0)
  // terminating-error@-1 {{expression is not an integral constant expression}}
  // terminating-error@#ctx {{contract failed during execution of constexpr function}}
  // terminating-note@-3 {{in call to 'f(0)'}}
};

struct BitField {
  int b : f(0);
  // terminating-error@-1 {{expression is not an integral constant expression}}
  // terminating-error@#ctx {{contract failed during execution of constexpr function}}
  // terminating-note@-3 {{in call to 'f(0)'}}
};

int switch_case(int v) {
  switch (v) {
  case f(0):
  // terminating-error@-1 {{case value is not a constant expression}}
  // terminating-error@#ctx {{contract failed during execution of constexpr function}}
  // terminating-note@-3 {{in call to 'f(0)'}}
    return 1;
  }
  return 0;
}

void noexcept_spec() noexcept(f(0) == 1);
// terminating-error@-1 {{noexcept specifier argument is not a constant expression}}
// terminating-error@#ctx {{contract failed during execution of constexpr function}}
// terminating-note@-3 {{in call to 'f(0)'}}

struct Explicit {
  explicit(f(0) == 1) Explicit(int);
  // terminating-error@-1 {{explicit specifier argument is not a constant expression}}
  // terminating-error@#ctx {{contract failed during execution of constexpr function}}
  // terminating-note@-3 {{in call to 'f(0)'}}
};

alignas(f(0) * 8) int aligned;
// terminating-error@-1 {{'aligned' attribute requires integer constant}}
// terminating-error@#ctx {{contract failed during execution of constexpr function}}
// terminating-note@-3 {{in call to 'f(0)'}}

void constexpr_if() {
  if constexpr (f(0) == 1) {
  // terminating-error@-1 {{constexpr if condition is not a constant expression}}
  // terminating-error@#ctx {{contract failed during execution of constexpr function}}
  // terminating-note@-3 {{in call to 'f(0)'}}
  }
}

void local_constexpr() {
  constexpr int local = f(0);
  // terminating-error@-1 {{constexpr variable 'local' must be initialized by a constant expression}}
  // terminating-error@#ctx {{contract failed during execution of constexpr function}}
  // terminating-note@-3 {{in call to 'f(0)'}}
}

template <class T> constexpr int templated = f(sizeof(T) - 1); // #templated
int use_templated = templated<int> + templated<char>;
// terminating-error@#templated {{constexpr variable 'templated<char>' must be initialized by a constant expression}}
// terminating-note@-2 {{in instantiation of variable template specialization 'contexts::templated<char>' requested here}}
// terminating-error@#ctx {{contract failed during execution of constexpr function}}
// terminating-note@#templated {{in call to 'f(0)'}}
} // namespace contexts
