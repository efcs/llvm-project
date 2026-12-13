// RUN: %clangxx -std=c++26 %s -fcontracts \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t
// RUN: %clangxx -std=c++26 %s -fcontracts -O2 \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -o %t.O2
// RUN: %t.O2

// A captureless lambda -- which has a conversion function to a pointer to
// function -- in the contract specifier of a member function, whose contract
// specifiers are parsed once the class is complete, followed by a
// postcondition naming the result: the result binding belongs to the member,
// and the postcondition sees the returned value.  Called with 7 (no
// violation) and with 3 (the postcondition is violated once); each predicate
// is evaluated once and the result binding reads the returned value.
//
// The shapes: the lambda called directly; converted to a pointer to function
// explicitly (unary `+`) and implicitly (inside a nested lambda); a lambda in
// a postcondition followed by another postcondition; a member template; a
// member of a class template; a member declared in the class and defined
// outside it.
//
// Mirror: g++.dg/contracts/cpp26/outlined-lambda-post-result-run.C

#include <contracts>

static int violations = 0;
static int pre_calls = 0;
static int post_calls = 0;
static int seen_r = 0;

// Globals are const in a predicate, so the counters change in functions.
static void note_pre() { ++pre_calls; }

void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violations;
}

static bool record(int r) {
  ++post_calls;
  seen_r = r;
  return r > 5;
}

struct Direct {
  int v(int x)
    pre ([](int q) { note_pre(); return q > 0; }(x))
    post (r: record(r))
  { return x; }
};

struct ExplicitConv {
  int v(int x)
    pre ((+[](int q) { note_pre(); return q > 0; })(x))
    post (r: record(r))
  { return x; }
};

struct ImplicitConv {
  int v(int x)
    pre ([](int y) {
      bool (*p)(int) = [](int q) { note_pre(); return q > 0; };
      return p(y);
    }(x))
    post (r: record(r))
  { return x; }
};

struct LambdaInPost {
  int v(int x)
    post (r: [](int q) { note_pre(); return q > 0; }(r))
    post (r: record(r))
  { return x; }
};

struct MemberTemplate {
  template <class T>
  T v(T x)
    pre ([](T q) { note_pre(); return q > 0; }(x))
    post (r: record(r))
  { return x; }
};

template <class T>
struct ClassTemplate {
  T v(T x)
    pre ([](T q) { note_pre(); return q > 0; }(x))
    post (r: record(r))
  { return x; }
};

struct OutOfLine {
  int v(int x)
    pre ([](int q) { note_pre(); return q > 0; }(x))
    post (r: record(r));
};

int OutOfLine::v(int x) { return x; }

template <class F>
static void check(F f) {
  violations = pre_calls = post_calls = seen_r = 0;
  if (f(7) != 7) __builtin_abort();
  if (violations != 0 || pre_calls != 1 || post_calls != 1 || seen_r != 7)
    __builtin_abort();

  violations = pre_calls = post_calls = seen_r = 0;
  if (f(3) != 3) __builtin_abort();
  if (violations != 1 || pre_calls != 1 || post_calls != 1 || seen_r != 3)
    __builtin_abort();
}

int main() {
  check([](int x) { Direct s; return s.v(x); });
  check([](int x) { ExplicitConv s; return s.v(x); });
  check([](int x) { ImplicitConv s; return s.v(x); });
  check([](int x) { LambdaInPost s; return s.v(x); });
  check([](int x) { MemberTemplate s; return s.v(x); });
  check([](int x) { ClassTemplate<int> s; return s.v(x); });
  check([](int x) { OutOfLine s; return s.v(x); });
}
