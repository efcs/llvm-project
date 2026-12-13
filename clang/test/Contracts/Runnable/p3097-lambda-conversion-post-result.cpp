// RUN: %clangxx -std=c++26 %s -fcontracts -fcontracts-p3097 \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontracts-p3097 -O2 \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -o %t.O2
// RUN: %t.O2

// P3097: a captureless lambda -- which has a conversion function to a
// pointer to function -- in the contract specifier of a virtual function,
// parsed once the class is complete, followed by a postcondition naming the
// result: the result binding sees the returned value in the interface checks
// of a virtual call and in the function's own.  Each function is called
// virtually on an object of its own class (its assertions are checked twice,
// as the interface's and as its own), virtually on a derived object whose
// override has no contract assertions (once, as the interface's), and
// directly (once); with 7 (no violation) and with 3 (each evaluation of the
// postcondition is violated).
//
// The shapes: the lambda called directly; converted to a pointer to function
// explicitly (unary `+`) and implicitly (inside a nested lambda); a lambda in
// a postcondition followed by another postcondition; a function declared in
// the class and defined outside it.
//
// Mirror: g++.dg/contracts/cpp26/p3097-outlined-lambda-post-result-observe.C

#include <contracts>

static int violations = 0;
static int pre_calls = 0;
static int post_calls = 0;
static int bad_r = 0;
static int expected_r = 0;

// Globals are const in a predicate, so the counters change in functions.
static void note_pre() { ++pre_calls; }

void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violations;
}

static bool record(int r) {
  ++post_calls;
  if (r != expected_r)
    ++bad_r;
  return r > 5;
}

struct Direct {
  virtual int v(int x)
    pre ([](int q) { note_pre(); return q > 0; }(x))
    post (r: record(r))
  { return x; }
};
struct DirectD : Direct {
  int v(int x) override { return x; }
};

struct ExplicitConv {
  virtual int v(int x)
    pre ((+[](int q) { note_pre(); return q > 0; })(x))
    post (r: record(r))
  { return x; }
};
struct ExplicitConvD : ExplicitConv {
  int v(int x) override { return x; }
};

struct ImplicitConv {
  virtual int v(int x)
    pre ([](int y) {
      bool (*p)(int) = [](int q) { note_pre(); return q > 0; };
      return p(y);
    }(x))
    post (r: record(r))
  { return x; }
};
struct ImplicitConvD : ImplicitConv {
  int v(int x) override { return x; }
};

struct LambdaInPost {
  virtual int v(int x)
    post (r: [](int q) { note_pre(); return q > 0; }(r))
    post (r: record(r))
  { return x; }
};
struct LambdaInPostD : LambdaInPost {
  int v(int x) override { return x; }
};

struct OutOfLine {
  virtual int v(int x)
    pre ([](int q) { note_pre(); return q > 0; }(x))
    post (r: record(r));
};
int OutOfLine::v(int x) { return x; }
struct OutOfLineD : OutOfLine {
  int v(int x) override { return x; }
};

// N is the number of times each assertion is checked per call.
template <class F>
static void check(F f, int n) {
  violations = pre_calls = post_calls = bad_r = 0;
  expected_r = 7;
  if (f(7) != 7) __builtin_abort();
  if (violations != 0 || pre_calls != n || post_calls != n || bad_r != 0)
    __builtin_abort();

  violations = pre_calls = post_calls = bad_r = 0;
  expected_r = 3;
  if (f(3) != 3) __builtin_abort();
  if (violations != n || pre_calls != n || post_calls != n || bad_r != 0)
    __builtin_abort();
}

template <class B, class D>
static void check_all() {
  // Virtually, on an object of the class itself.
  check([](int x) { B b; B &rb = b; return rb.v(x); }, 2);
  // Virtually, on a derived object.
  check([](int x) { D d; B &rb = d; return rb.v(x); }, 1);
  // Directly.
  check([](int x) { B b; return b.v(x); }, 1);
}

int main() {
  check_all<Direct, DirectD>();
  check_all<ExplicitConv, ExplicitConvD>();
  check_all<ImplicitConv, ImplicitConvD>();
  check_all<LambdaInPost, LambdaInPostD>();
  check_all<OutOfLine, OutOfLineD>();
}
