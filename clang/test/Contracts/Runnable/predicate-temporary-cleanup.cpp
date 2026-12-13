// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -O2 -o %t.O2
// RUN: %t.O2

// The temporaries a predicate creates are destroyed at the end of the
// predicate's full-expression: before the violation handler is called when
// the predicate is false, and on the way out when the predicate exits via an
// exception -- in a postcondition naming the result, in a member function's,
// in a function template's, and in a contract_assert.

#include <contracts>

static int alive = 0;
static int alive_in_handler = -1;
static int violations = 0;
static bool throw_in_valid = false;

void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violations;
  alive_in_handler = alive;
}

struct PredicateTemporary {
  bool ok;
  PredicateTemporary(bool ok) : ok(ok) { ++alive; }
  PredicateTemporary(const PredicateTemporary &o) : ok(o.ok) { ++alive; }
  ~PredicateTemporary() { --alive; }
  bool valid() const {
    if (throw_in_valid)
      throw 1;
    return ok;
  }
};

struct Result {
  bool ok;
  PredicateTemporary predicate() const { return PredicateTemporary(ok); }
};

Result ordinary(bool ok) post(result : result.predicate().valid()) {
  return Result{ok};
}

struct DelayedMember {
  Result get(bool ok) post(result : result.predicate().valid()) {
    return Result{ok};
  }
};

template <class T> T templated(bool ok) post(result : result.predicate().valid()) {
  return T{ok};
}

void asserted(bool ok) { contract_assert(PredicateTemporary(ok).valid()); }

static void check(int expected_violations) {
  if (violations != expected_violations || alive != 0 || alive_in_handler != 0)
    __builtin_abort();
  alive_in_handler = -1;
}

int main() {
  DelayedMember member;
  ordinary(true);
  member.get(true);
  templated<Result>(true);
  asserted(true);
  if (violations != 0 || alive != 0)
    __builtin_abort();

  ordinary(false);
  check(1);
  member.get(false);
  check(2);
  templated<Result>(false);
  check(3);
  asserted(false);
  check(4);

  // A predicate exiting via an exception is a violation too; its temporaries
  // are destroyed before the handler runs.
  throw_in_valid = true;
  ordinary(true);
  check(5);
  asserted(true);
  check(6);
}
