// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/GPart.cppm -fmodule-output=%t/G-Contracts.pcm -o %t/GPart.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/G.cppm -fmodule-output=%t/G.pcm -o %t/G.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/H.cppm -fmodule-output=%t/H.pcm -o %t/H.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fprebuilt-module-path=%t %t/main.cpp %t/GPart.o %t/G.o %t/H.o -o %t/a.out
// RUN: %t/a.out
// RUN: rm -f %t/*.pcm %t/*.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fmodules-reduced-bmi -fprebuilt-module-path=%t -c %t/GPart.cppm -fmodule-output=%t/G-Contracts.pcm -o %t/GPart.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fmodules-reduced-bmi -fprebuilt-module-path=%t -c %t/G.cppm -fmodule-output=%t/G.pcm -o %t/G.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fmodules-reduced-bmi -fprebuilt-module-path=%t -c %t/H.cppm -fmodule-output=%t/H.pcm -o %t/H.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fprebuilt-module-path=%t %t/main.cpp %t/GPart.o %t/G.o %t/H.o -o %t/b.out
// RUN: %t/b.out

// Contracts declared in a module partition (class template members, a
// member template, a function template, an inline function), re-exported by
// the primary interface with `export import :Contracts`, and again by a
// second module with `export import G`, are checked when an importer of the
// last one uses them.

//--- GPart.cppm
export module G:Contracts;

export namespace partitioned {
template <int Limit> struct Guard {
  int value;
  int clamp(const int x) const pre(x >= 0) post(r : r >= 0) {
    return x < Limit ? x : Limit;
  }
  template <int Bias>
  int biased(const int x) const pre(Bias >= 0) pre(x >= 0)
      post(r : r >= value) {
    return value + x + Bias;
  }
};

template <typename T> T part_identity(const T x) pre(x > T{}) post(r : r >= x) {
  return x;
}

inline int part_inline(const int x) pre(x > 0) post(r : r >= x) { return x; }
} // namespace partitioned

//--- G.cppm
export module G;
export import :Contracts;

export namespace partitioned {
template <int Bias>
int primary_wrap(const Guard<Bias> &guard, const int x) pre(x >= 0)
    post(r : r >= guard.value) {
  return guard.template biased<1>(x);
}
} // namespace partitioned

//--- H.cppm
export module H;
export import G;

export namespace reexported {
inline int through_reexport(const int x) pre(x > 0) post(r : r >= x) {
  partitioned::Guard<8> guard{x};
  return partitioned::primary_wrap<8>(guard, x);
}
template <typename T> T reexport_identity(const T x) pre(x > T{}) {
  return partitioned::part_identity(x);
}
} // namespace reexported

//--- main.cpp
import H;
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
  partitioned::Guard<4> g{1};
  g.clamp(-1); // pre fails; post (-1 >= 0) fails
  expect(2);
  g.biased<0>(-5); // pre (x >= 0) fails; post (-4 >= 1) fails
  expect(4);
  partitioned::part_identity(0); // pre fails
  expect(5);
  partitioned::part_inline(0); // pre fails
  expect(6);
  partitioned::primary_wrap<1>(partitioned::Guard<1>{5}, -1);
  // primary_wrap pre fails, biased's pre (x >= 0) fails, biased's post
  // (5 >= 5) holds, primary_wrap's post (5 >= 5) holds
  expect(8);
  reexported::through_reexport(0); // pre fails; primary_wrap and biased fine
  expect(9);
  reexported::reexport_identity(0); // its pre, and part_identity's
  expect(11);
}

// REQUIRES: contracts-libcxx, native
