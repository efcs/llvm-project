// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/ITypes.cppm -fmodule-output=%t/I-Types.pcm -o %t/ITypes.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/IAlgo.cppm -fmodule-output=%t/I-Algo.pcm -o %t/IAlgo.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/I.cppm -fmodule-output=%t/I.pcm -o %t/I.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/I-impl.cpp -o %t/I-impl.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fprebuilt-module-path=%t %t/main.cpp %t/ITypes.o %t/IAlgo.o %t/I.o %t/I-impl.o -o %t/a.out
// RUN: %t/a.out

// Class templates with contracts in one partition (with an explicit
// specialization that has contracts of its own), function templates and a
// member template in another that imports the first, an interface that
// re-exports both and has a private module fragment, and an implementation
// unit defining a function the interface declared with contracts: each
// contract is checked where an importer, or the implementation unit, calls
// the function.

//--- ITypes.cppm
export module I:Types;

export namespace advanced {
template <typename T>
concept NonNegative = requires(T value) { value >= T{}; };

template <typename T> struct Box {
  T value;
  T get() const post(r : r >= T{}) { return value; }
  template <int Scale>
  T scaled(const T x) const pre(Scale > 0) pre(x >= T{}) post(r : r >= value) {
    return value + x * static_cast<T>(Scale);
  }
};

template <typename T> struct Selector {
  static int id(const int x) pre(x >= 0) post(r : r >= x) { return x; }
};
template <> struct Selector<int> {
  static int id(const int x) pre(x > 0) post(r : r == x) { return x; }
};
} // namespace advanced

//--- IAlgo.cppm
export module I:Algo;
import :Types;

export namespace advanced {
template <typename T>
  requires NonNegative<T>
T combine(const Box<T> &lhs, const Box<T> &rhs) pre(lhs.value >= T{})
    pre(rhs.value >= T{}) post(r : r >= lhs.value) {
  return lhs.value + rhs.value;
}

struct Runner {
  template <typename T>
  T operator()(const Box<T> &box, const T increment) const
      pre(increment >= T{}) post(r : r >= box.value) {
    return box.value + increment;
  }
};
} // namespace advanced

//--- I.cppm
export module I;
export import :Types;
export import :Algo;

namespace advanced {
int hidden_adjust(const int x) pre(x > 0) post(r : r > x);
}

export namespace advanced {
inline int private_backed(const int x) pre(x > 0) { return hidden_adjust(x); }
int impl_defined(const int x) pre(x > 0) post(r : r >= x);
} // namespace advanced

module :private;
namespace advanced {
int hidden_adjust(const int x) { return x + 1; }
} // namespace advanced

//--- I-impl.cpp
module I;
namespace advanced {
int impl_defined(const int x) { return x; }
} // namespace advanced

//--- main.cpp
import I;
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
  advanced::Box<int> neg{-1};
  neg.get(); // post fails
  expect(1);
  neg.scaled<1>(-1); // pre (x >= 0) fails; post (-2 >= -1) fails
  expect(3);
  advanced::Selector<int>::id(0); // the specialization's pre (x > 0) fails
  expect(4);
  advanced::Selector<long>::id(0); // the primary's pre (x >= 0) holds
  expect(4);
  advanced::combine(neg, neg); // both pres; post (-2 >= -1) fails
  expect(7);
  advanced::Runner{}(neg, -1); // pre fails; post (-2 >= -1) fails
  expect(9);
  advanced::private_backed(0); // its pre, and hidden_adjust's
  expect(11);
  advanced::impl_defined(0); // pre fails; post (0 >= 0) holds
  expect(12);
}

// REQUIRES: contracts-libcxx, native
