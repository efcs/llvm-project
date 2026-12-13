// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -c %t/E.cppm -fmodule-output=%t/E.pcm -o %t/E.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fmodule-file=E=%t/E.pcm %t/main.cpp %t/E.o -o %t/a.out
// RUN: %t/a.out
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fmodules-reduced-bmi -c %t/E.cppm -fmodule-output=%t/E-reduced.pcm -o %t/E-reduced.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fmodule-file=E=%t/E-reduced.pcm %t/main.cpp %t/E-reduced.o -o %t/b.out
// RUN: %t/b.out

// Contracts declared in an exported inline namespace on a constrained
// function template, on the constructor and members (including a member
// template and a call operator) of a class template, and on non-template
// functions, are checked when an importer uses them.

//--- E.cppm
export module E;

export namespace complex {
inline namespace v1 {

template <typename T>
concept Positive = requires(T value) { value > T{}; };

template <typename T>
  requires Positive<T>
T constrained_identity(const T x) pre(x > T{}) post(r : r >= x) {
  return x;
}

template <typename T, int Bias> struct Accumulator {
  T base;

  Accumulator(const T b) pre(b > T{}) post(base >= T{}) : base(b) {}

  T member_add(const T x) const pre(x >= T{}) post(r : r >= base) {
    return base + x + static_cast<T>(Bias);
  }

  template <typename U>
  U member_convert(const U value) const pre(value >= U{}) post(r : r >= value) {
    return value;
  }

  T operator()(const T factor) const pre(factor > T{}) post(r : r >= base) {
    return base * factor;
  }
};

template <typename T, int Bias>
T accumulate(const Accumulator<T, Bias> &acc, const T x) pre(x >= T{})
    post(r : r >= acc.base) {
  return acc.base + x + static_cast<T>(Bias);
}

struct ComplexCallable {
  int value;
  int operator()(const int factor) const pre(factor > 0) post(r : r >= value) {
    return value * factor;
  }
};

int namespace_fn(const int x) pre(x > 0) post(r : r >= x) { return x; }

} // namespace v1
} // namespace complex

//--- main.cpp
import E;
#include <contracts>

static int reported = 0;
void handle_contract_violation(const std::contracts::contract_violation &) {
  ++reported;
}

static void expect(int n) {
  if (reported != n)
    __builtin_abort();
}

int main() {
  complex::constrained_identity(1);
  complex::v1::constrained_identity(-1); // pre fails
  expect(1);
  complex::Accumulator<int, 0> acc(-1); // pre fails; post (base >= 0) fails
  expect(3);
  complex::Accumulator<int, 0> ok(2);
  ok.member_add(-1); // pre fails; post (1 >= 2) fails
  expect(5);
  ok.member_convert(-1L); // pre fails
  expect(6);
  ok(0); // pre fails; post (0 >= 2) fails
  expect(8);
  complex::accumulate(ok, -5); // pre fails; post (-3 >= 2) fails
  expect(10);
  complex::ComplexCallable{3}(1); // post (3 >= 3) holds
  expect(10);
  complex::namespace_fn(0); // pre fails; post (0 >= 0) holds
  expect(11);
}

// REQUIRES: contracts-libcxx, native
