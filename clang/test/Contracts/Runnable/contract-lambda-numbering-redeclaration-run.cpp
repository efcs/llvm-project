// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=enforce %libcxx_flags -o %t
// RUN: %t
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=enforce %libcxx_flags -O2 -o %t.O2
// RUN: %t.O2

// A lambda in the precondition of an inline function's first declaration and
// a lambda in its later definition are distinct closure types: calling the
// definition's lambda must not call the predicate's.

inline int f(int x) pre([](int v) { return v > 0; }(x));
inline int f(int x) {
  auto l = [](int v) { return v + 41; };
  return l(x);
}

int main() {
  if (f(1) != 42)
    __builtin_abort();
}
