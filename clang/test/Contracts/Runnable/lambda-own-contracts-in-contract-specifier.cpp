// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t

// A lambda in a function contract specifier, with contract assertions of its
// own (the shapes of ../lambda-own-contracts-in-contract-specifier.cpp):
// each lambda's own assertion checks `< 5` and the predicate it returns
// checks `> 0`, so a call with 1 violates nothing and a call with 7 violates
// only the lambda's own assertion, once -- which shows that the assertion
// saw the value it was given, through its own parameter, its own result
// name or a capture.
//
// The program runs under the observe semantic.

#include <contracts>
#include <cstdio>

static int viol = 0;
static int failures = 0;
void handle_contract_violation(const std::contracts::contract_violation &) {
  ++viol;
}

static void check(const char *what, int want) {
  if (viol != want) {
    std::printf("FAIL: %s: expected %d violations, got %d\n", what, want,
                viol);
    ++failures;
  }
  viol = 0;
}

// Its own parameter in its own precondition.
inline int f1(int x) pre([](int q) pre(q < 5) { return q > 0; }(x)) {
  return x;
}

// Its own result name in its own postcondition.
inline int f2(int x) pre([](int q) post(r: r < 5) { return q; }(x) > 0) {
  return x;
}

// A contract_assert in its body.
inline int f3(int x) pre([](int q) {
  contract_assert(q < 5);
  return q > 0;
}(x)) {
  return x;
}

struct S {
  int g(int x) pre([](int q) pre(q < 5) { return q > 0; }(x));
};
int S::g(int x) { return x; }

template <class T> T t(T x) pre([](T q) pre(q < 5) { return q > 0; }(x)) {
  return x;
}

// The lambda in a postcondition.
inline int f6(int x)
  post(r: [](const int q) pre(q < 5) post(s: s == q) { return q; }(r) > 0) {
  return x;
}

// A generic lambda.
inline int f7(int x) pre([](auto q) pre(q < 5) { return q > 0; }(x)) {
  return x;
}

// A lambda in the lambda's own precondition.
inline int nest(int x)
  pre([](int q) pre([](int w) pre(w < 5) { return w > 0; }(q)) {
    return q > 0;
  }(x)) {
  return x;
}

// A lambda in the lambda's body.
inline int nestb(int x)
  pre([](int q) { return [](int w) pre(w < 5) { return w > 0; }(q); }(x)) {
  return x;
}

// An explicit capture in the lambda's own precondition and postcondition,
// and in a lambda in its own precondition.
inline int k1(int x) pre([x](int q) pre(x < 5) { return q > 0; }(x)) {
  return x;
}

inline int k2(int x)
  pre([x](int q) post(r: r == x && r < 5) { return q; }(x) > 0) {
  return x;
}

inline int k4(int x)
  pre([x](int q) pre([=] { return x < 5 && q > 0; }()) { return q > 0; }(x)) {
  return x;
}

#define CASE(name, call)                                                       \
  do {                                                                         \
    (void)call(1);                                                             \
    check(name ", satisfied", 0);                                              \
    (void)call(7);                                                             \
    check(name ", violated", 1);                                               \
  } while (0)

int main() {
  S s;
  CASE("own parameter in own precondition", f1);
  CASE("own result name in own postcondition", f2);
  CASE("contract_assert in the lambda's body", f3);
  CASE("member function", s.g);
  CASE("function template", t<int>);
  CASE("lambda in a postcondition", f6);
  CASE("generic lambda", f7);
  CASE("lambda in the lambda's own precondition", nest);
  CASE("lambda in the lambda's body", nestb);
  CASE("captured parameter in own precondition", k1);
  CASE("captured parameter in own postcondition", k2);
  CASE("captured parameter in a lambda in own precondition", k4);
  return failures;
}
