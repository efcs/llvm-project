// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A lambda in a function contract specifier may have contract assertions of
// its own.  They are the lambda's: its own parameters and its own result
// name are named in them, not entities of the enclosing function, and are
// not captures.  The shapes: a precondition naming its own parameter, a
// postcondition naming its own result name, a contract_assert in its body,
// the lambda in a member function's and a function template's specifier, in
// a postcondition, a generic lambda, and nested lambdas (in the lambda's own
// contract and in its body).  Codegen: ...-codegen.cpp; run time:
// Runnable/lambda-own-contracts-in-contract-specifier.cpp.

inline int f1(int x) pre([](int q) pre(q > 0) { return q > 0; }(x)) {
  return x;
}

inline int f2(int x) pre([](int q) post(r: r > 0) { return q; }(x) > 0) {
  return x;
}

inline int f3(int x) pre([](int q) {
  contract_assert(q > 0);
  return q > 0;
}(x)) {
  return x;
}

struct S {
  int g(int x) pre([](int q) pre(q > 0) { return q > 0; }(x));
};
int S::g(int x) { return x; }

template <class T> bool t(T x) pre([](T q) pre(q > 0) { return q > 0; }(x)) {
  return true;
}
template bool t<int>(int);

// A non-reference parameter a postcondition names must be const, the
// lambda's own as much as a function's.
inline int f6(int x)
  post(r: [](const int q) pre(q > 0) post(s: s == q) { return q; }(r) > 0) {
  return x;
}

inline int f7(int x) pre([](auto q) pre(q > 0) post(r: r) { return q > 0; }(x)) {
  return x;
}

inline int nest(int x)
  pre([](int q) pre([](int w) pre(w > 0) { return w > 0; }(q)) {
    return q > 0;
  }(x)) {
  return x;
}

inline int nestb(int x)
  pre([](int q) { return [](int w) pre(w > 0) { return w > 0; }(q); }(x)) {
  return x;
}

// Captures: an explicitly captured parameter is named in the lambda's own
// precondition and postcondition.
inline int k1(int x) pre([x](int q) pre(x > 0) { return q > 0; }(x)) {
  return x;
}

inline int k2(int x) pre([x](int q) post(r: r == x) { return q; }(x) > 0) {
  return x;
}

inline int k4(int x)
  pre([x](int q) pre([=] { return x > 0 && q > 0; }()) { return q > 0; }(x)) {
  return x;
}

// A capture-default capturing a parameter only because the lambda's own
// contract assertions name it is ill-formed ([expr.prim.lambda.capture]),
// also when the name is in a lambda in that contract.
inline int k3(int x)
  pre([=](int q) pre(x > 0) { return q > 0; }(x)) { // expected-error {{local entity 'x' is used only in contract assertions}}
  // expected-note@-1 {{capture of local entity 'x' is required here}}
  // expected-note@-2 {{within contract context introduced here}}
  // expected-note@-3 {{add 'x' to the capture list}}
  return x;
}

inline int k5(int x)
  pre([=](int q) pre([=] { return x > 0 && q > 0; }()) { return q > 0; }(x)) { // expected-error {{local entity 'x' is used only in contract assertions}}
  // expected-note@-1 {{capture of local entity 'x' is required here}}
  // expected-note@-2 {{within contract context introduced here}}
  // expected-note@-3 {{add 'x' to the capture list}}
  return x;
}

// The same through a lambda in a contract_assert in the lambda's body, and
// through the lambda's own postcondition, in a function and in a function
// template (diagnosed once, on instantiation).
inline int k7(int x) pre([=](int q) { contract_assert([=] { return x > 0; }()); return q > 0; }(x)) { // expected-error {{local entity 'x' is used only in contract assertions}} expected-note {{capture of local entity 'x' is required here}} expected-note {{within contract context introduced here}} expected-note {{add 'x' to the capture list}}
  return x;
}

inline int k6(int x) pre([=](int q) post(r: r == x) { return q; }(x) > 0) { // expected-error {{local entity 'x' is used only in contract assertions}} expected-note {{capture of local entity 'x' is required here}} expected-note {{within contract context introduced here}} expected-note {{add 'x' to the capture list}}
  return x;
}

template <class T>
T k6t(T x) pre([=](T q) post(r: r == x) { return q; }(x) > 0) { // expected-error {{local entity 'x' is used only in contract assertions}} expected-note {{capture of local entity 'x' is required here}} expected-note {{within contract context introduced here}} expected-note {{add 'x' to the capture list}}
  return x;
}
template int k6t<int>(int); // expected-note {{in instantiation of function template specialization 'k6t<int>' requested here}}

// A capture the lambda's body also odr-uses is not made only for contract
// assertions: valid in a contract specifier and in a function body.
inline int k6v(int x)
  pre([=](int q) post(r: r == x) { return x == q ? q : x; }(x) > 0) {
  return x;
}

inline int k7v(int x)
  pre([=](int q) { contract_assert([=] { return x > 0; }()); return q == x; }(x)) {
  return x;
}

inline int b1(int x) {
  return [=](int q) pre(x > 0) post(r: r > x) { return q + x; }(x);
}

inline int b2(int x) {
  return [=](int q) { contract_assert([=] { return x > 0; }()); return q + x; }(x);
}

int use(int a) {
  S s;
  return f1(a) + f2(a) + f3(a) + s.g(a) + t(a) + f6(a) + f7(a) + nest(a) +
         nestb(a) + k1(a) + k2(a) + k4(a) + k6v(a) + k7v(a) + b1(a) + b2(a);
}
