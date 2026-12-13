// RUN: %clangxx -std=c++26 -fcontracts %s %libcxx_flags -o %t && %t
// RUN: %clangxx -std=c++26 -fcontracts -O2 %s %libcxx_flags -o %t.O2 && %t.O2
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %s %libcxx_flags -o %t.obs && %t.obs

// When the contract-violation handler exits via an exception from a
// constructor's postcondition, the constructed subobjects -- members, bases
// and, for a complete object, virtual bases -- are destroyed
// ([except.ctor]); for a delegating constructor, the whole object, through
// its destructor.  So are they when it exits from a destructor's
// precondition: the destructor invocations that would follow its body are
// performed.  A function-try-block covers neither.

#include <contracts>

void handle_contract_violation(const std::contracts::contract_violation &) {
  throw 42;
}

int live = 0;
int dtors = 0;
struct M {
  M() { ++live; }
  ~M() { --live; }
};
struct B {
  B() { ++live; }
  ~B() { --live; }
};
struct V {
  V() { ++live; }
  ~V() { --live; }
};

// Constructor postconditions.
struct C {
  M m;
  C() post(false) {}
};
struct CA {
  M m[3];
  CA() post(false) {}
};
struct CB : B, virtual V {
  M m;
  CB() post(false) {}
};
// A base subobject: CD's constructor destroys the V it constructed.
struct CD : CB {
  M m2;
  CD() {}
};
struct CDel {
  M m;
  CDel(int) {}
  CDel() post(false) : CDel(1) {}
  ~CDel() { ++dtors; }
};
struct CTry {
  M m;
  CTry() post(false) try {
  } catch (...) {
    live = -100;
  }
};
struct CEarly {
  M m;
  CEarly(bool b) post(false) {
    if (b)
      return;
    ++live;
    --live;
  }
};

// Destructor preconditions.
struct D {
  M m;
  ~D() noexcept(false) pre(false) {}
};
struct DB : B, virtual V {
  M m;
  ~DB() noexcept(false) pre(false) {}
};
struct DTry {
  M m;
  ~DTry() noexcept(false) pre(false) try {
  } catch (...) {
    live = -100;
  }
};

template <class T, class... A> bool check(A... a) {
  live = 0;
  try {
    T t(a...);
  } catch (int) {
  }
  return live == 0;
}

template <class T> bool check_dtor() {
  live = 0;
  try {
    T t;
  } catch (int) {
  }
  return live == 0;
}

int main() {
  if (!check<C>())
    return 1;
  if (!check<CA>())
    return 2;
  if (!check<CB>())
    return 3;
  if (!check<CD>())
    return 4;
  if (!check<CDel>() || dtors != 1)
    return 5;
  if (!check<CTry>())
    return 6;
  if (!check<CEarly>(true) || !check<CEarly>(false))
    return 7;
  if (!check_dtor<D>())
    return 8;
  if (!check_dtor<DB>())
    return 9;
  if (!check_dtor<DTry>())
    return 10;
  return 0;
}
