// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %s %libcxx_flags -o %t && %t
// REQUIRES: contracts-libcxx, native

// At run time, the contract assertions of a union's copy constructor and
// copy assignment operator defaulted on a later declaration are evaluated:
// a call is made, around the copy of the object representation, rather
// than the copy alone, and the call makes the copy.
// union-defaulted-assign-contract-constexpr.cpp checks the same in constant
// evaluation.

int checks = 0;
bool check() { ++checks; return true; }

union U {
  int i;
  U() {}
  U(const U &o) pre(check()) post(check() && i == o.i);
  U &operator=(const U &o) pre(check()) post(r : check() && r.i == o.i);
};
U::U(const U &) = default;
U &U::operator=(const U &) = default;

int main() {
  U a;
  a.i = 1;
  U b(a);
  U c;
  c = a;
  return checks == 4 && b.i == 1 && c.i == 1 ? 0 : 1;
}
