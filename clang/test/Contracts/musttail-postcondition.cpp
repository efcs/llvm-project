// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu -fsyntax-only -verify %s

// A [[clang::musttail]] return in a function with a postcondition is
// rejected, whatever the semantic: the postconditions are evaluated after
// the call returns ([expr.call]), so the call is not in tail position.
// A precondition is no obstacle.



int g(int);

int f(int x) post(r : r > 0) { // expected-note {{postcondition here}}
  [[clang::musttail]] return g(x); // expected-error {{cannot perform a tail call from a function with a postcondition}} \
                                   // expected-note {{tail call required by 'clang::musttail' attribute here}}
}

int p(int x) pre(x > 0) {
  [[clang::musttail]] return g(x);
}

// The postcondition of an earlier declaration is the definition's too.
int d(int x) post(r : r > 0); // expected-note {{postcondition here}}
int d(int x) {
  [[clang::musttail]] return g(x); // expected-error {{cannot perform a tail call from a function with a postcondition}} \
                                   // expected-note {{tail call required by 'clang::musttail' attribute here}}
}

struct S {
  int m(int x) const;
  int n(int x) const post(r : r > 0) { // expected-note {{postcondition here}}
    [[clang::musttail]] return m(x); // expected-error {{cannot perform a tail call from a function with a postcondition}} \
                                     // expected-note {{tail call required by 'clang::musttail' attribute here}}
  }
};

template <class T> T t(T x) post(r : r > 0) { // expected-note {{postcondition here}}
  [[clang::musttail]] return g(x); // expected-error {{cannot perform a tail call from a function with a postcondition}} \
                                   // expected-note {{tail call required by 'clang::musttail' attribute here}}
}
int use() { return t(1); } // expected-note {{in instantiation of function template specialization 't<int>' requested here}}

auto l = [](int x) -> int post(r : r > 0) { // expected-note {{postcondition here}}
  [[clang::musttail]] return g(x); // expected-error {{cannot perform a tail call from a function with a postcondition}} \
                                   // expected-note {{tail call required by 'clang::musttail' attribute here}}
};
