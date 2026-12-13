// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -c %t/B.cppm -fmodule-output=%t/B.pcm -o %t/B.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fmodule-file=B=%t/B.pcm %t/main.cpp %t/B.o -o %t/a.out
// RUN: %t/a.out
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fmodules-reduced-bmi -c %t/B.cppm -fmodule-output=%t/B-reduced.pcm -o %t/B-reduced.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fmodule-file=B=%t/B-reduced.pcm %t/main.cpp %t/B-reduced.o -o %t/b.out
// RUN: %t/b.out

// Contracts of templates exported from a module -- a function template, a
// template with a non-type template parameter, a contract_assert in a
// template body, a call operator, and a postcondition whose predicate
// creates a temporary -- are checked when an importer instantiates and calls
// them, through a full or a reduced module interface.

//--- B.cppm
export module B;

export template <typename T>
T safe_add(const T a, const T b) pre(a > T{}) pre(b > T{}) post(r : r > a) {
  return a + b;
}

export template <int N> int nttp_value() pre(N > 0) post(r : r == N) {
  return N;
}

export template <typename T> T module_asserted(const T x) {
  contract_assert(x > T{});
  return x;
}

export struct ModuleCallable {
  int value;
  int operator()(const int scale) const pre(scale > 0) post(r : r >= value) {
    return value * scale;
  }
};

export int temporaries_destroyed = 0;
export struct PredicateTemporary {
  bool ok;
  ~PredicateTemporary() { ++temporaries_destroyed; }
  bool valid() const { return ok; }
};
export struct TemporaryResult {
  bool ok;
  PredicateTemporary predicate() const { return {ok}; }
};
export template <typename T>
T make_temporary_result(const bool ok) post(result : result.predicate().valid()) {
  return T{ok};
}

//--- main.cpp
import B;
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
  safe_add(1, 2);
  expect(0);
  safe_add(-1, 0); // both preconditions and the postcondition
  expect(3);
  nttp_value<1>();
  nttp_value<0>(); // the precondition only
  expect(4);
  module_asserted(-1.0);
  expect(5);
  ModuleCallable{2}(0); // pre (0 > 0) fails; post (0 >= 2) fails
  expect(7);
  make_temporary_result<TemporaryResult>(true);
  expect(7);
  make_temporary_result<TemporaryResult>(false);
  expect(8);
  if (temporaries_destroyed != 2)
    __builtin_abort();
}

// REQUIRES: contracts-libcxx, native
