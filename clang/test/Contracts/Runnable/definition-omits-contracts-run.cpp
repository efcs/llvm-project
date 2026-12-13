// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t && %t
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe -O2 %libcxx_flags -o %t2 && %t2

// A definition that omits the contracts of its function's first declaration,
// and names its parameters differently (or not at all), is given no copy of
// them: they stay with the first declaration, and code generation maps its
// parameters to the definition's.  The checks read the arguments the
// definition received, and the result it returned.
//
// Static counterpart: definition-omits-contracts-constexpr.cpp.

#include <contracts>

static int reported = 0;
void handle_contract_violation(const std::contracts::contract_violation &) {
  ++reported;
}

int renamed(const int x, const int w) pre(x > w) post(r : r > x);
int renamed(const int y, const int z) { return y + z; }

int unnamed(const int x) pre(x > 0);
int unnamed(const int) { return 1; }

struct S {
  int m;
  int method(const int x) pre(x > m) post(r : r == x + m);
  static int smethod(int x) pre(x > 0);
};
int S::method(const int y) { return y + m; }
int S::smethod(int y) { return y; }

// A reference parameter the definition writes through: the precondition
// reads the object it refers to.
void set(int &x) pre(x == 0) post(x == 1);
void set(int &y) { y = 1; }

// A lambda in the predicate capturing the parameter.
int captured(int x) pre([&] { return x > 0; }());
int captured(int y) { return y; }

template <class F> bool call(F f, int v) { return f(v); }
int via_template(int x) pre(call([](int v) { return v > 0; }, x));
int via_template(int y) { return y; }

int main() {
  renamed(2, 1);
  unnamed(1);
  S{1}.method(2);
  S::smethod(1);
  int i = 0;
  set(i);
  captured(1);
  via_template(1);
  if (reported != 0)
    __builtin_abort();

  renamed(1, 2);    // pre
  renamed(2, -5);   // post
  unnamed(0);       // pre
  S{3}.method(2);   // pre
  S::smethod(0);    // pre
  set(i);           // pre (i is already 1)
  captured(0);      // pre
  via_template(-1); // pre
  if (reported != 8)
    __builtin_abort();
}

// REQUIRES: contracts-libcxx, native
