// RUN: %clangxx -std=c++26 -fcontracts %s %libcxx_flags -o %t && %t
// RUN: %clangxx -std=c++26 -fcontracts -O2 %s %libcxx_flags -o %t.O2 && %t.O2

// A postcondition is evaluated before the parameters are destroyed
// ([expr.call]), also a parameter the callee destroys: a
// [[clang::trivial_abi]] class, on the Itanium ABI.  The
// postconditions are evaluated from a cleanup inside the parameters'
// cleanups, on every return path.  post-callee-destroyed-param-codegen.cpp
// checks the order in the IR.

struct [[clang::trivial_abi]] P {
  int v = 1;
  P() {}
  P(const P &o) : v(o.v) {}
  ~P() { v = -1; }
};

bool alive(const P &p) { return p.v == 1; }

__attribute__((noinline)) void f(const P p) post(alive(p)) {}
__attribute__((noinline)) int g(const P p, bool early) post(r : r == 1 && alive(p)) {
  if (early)
    return 1;
  return p.v;
}

template <class T>
__attribute__((noinline)) T h(const T p) post(r : alive(p) && alive(r)) {
  return p;
}

struct C {
  int seen = 0;
  __attribute__((noinline)) C(const P p) post(alive(p)) : seen(p.v) {}
};

int main() {
  f(P());
  if (g(P(), true) != 1 || g(P(), false) != 1)
    return 1;
  if (h(P()).v != 1)
    return 2;
  C c{P()};
  return c.seen == 1 ? 0 : 3;
}
