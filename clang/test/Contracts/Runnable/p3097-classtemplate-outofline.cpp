// RUN: %clangxx -std=c++26 %s -fcontracts -fcontracts-p3097 \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t

// A contract declared in-class on a virtual member of a CLASS TEMPLATE, where
// that member is DEFINED OUT-OF-LINE: the shape of
// contract-classtemplate-outofline.cpp for P3097.  The interface contract is
// instantiated on odr-use rather than with the definition, through a second
// copy of the comparison InstantiateContractSpecifier's idempotence guard
// makes, and is evaluated against THIS call's argument -- it must fire on the
// bad call and stay silent on the good one.

#include <contracts>
#include <cstdio>

static int violation_count = 0;

void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violation_count;
}

static int failures = 0;

static void expect(int expected, const char *what) {
  if (violation_count != expected) {
    std::printf("FAIL: %s: expected %d violation(s), got %d\n", what, expected,
                violation_count);
    ++failures;
  }
  violation_count = 0;
}

struct Base {
  virtual ~Base() {}
  virtual int vf(int x) { return x; }
};
template <int N> struct Virt : Base {
  int vf(int x) override pre(x >= 0);
};
template <int N> int Virt<N>::vf(int x) { return x; }

int main() {
  // Call the virtual member polymorphically, so the interface contract is
  // reached through the dispatch wrapper.
  Virt<1> v;
  Base &b = v;
  b.vf(1);
  expect(0, "Virt good");
  b.vf(-1);
  expect(1, "Virt bad");

  if (failures == 0)
    std::puts("PASS");
  return failures;
}
