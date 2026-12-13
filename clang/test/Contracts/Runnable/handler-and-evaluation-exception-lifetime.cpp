// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -O2 -o %t.O2
// RUN: %t.O2

// A predicate that exits via an exception is a contract violation whose
// detection mode is evaluation_exception; the violation handler runs while
// that exception is being handled, so std::current_exception() is it.  When
// the handler returns (observe), the predicate's exception is destroyed and
// nothing is left uncaught or current.  When the handler throws, its
// exception propagates out of the function and the predicate's exception is
// destroyed: only the handler's exception is then active.

#include <cassert>
#include <contracts>
#include <exception>

struct Tracked {
  Tracked() { ++alive; }
  Tracked(const Tracked &) { ++alive; }
  ~Tracked() { --alive; }
  static int alive;
};
int Tracked::alive = 0;

struct ViolationThrown {
  int id;
};

static int violations = 0;
static bool throw_from_handler = false;
static bool saw_predicate_exception = false;

void handle_contract_violation(const std::contracts::contract_violation &v) {
  ++violations;
  assert(v.detection_mode() ==
         std::contracts::detection_mode::evaluation_exception);
  saw_predicate_exception = false;
  try {
    std::rethrow_exception(std::current_exception());
  } catch (const Tracked &) {
    saw_predicate_exception = Tracked::alive >= 1;
  }
  if (throw_from_handler)
    throw ViolationThrown{violations};
}

bool throws() { throw Tracked(); }

void checked(int x) pre(x > 0 || throws()) {}

int main() {
  checked(-1);
  assert(violations == 1);
  assert(saw_predicate_exception);
  assert(Tracked::alive == 0);
  assert(std::current_exception() == nullptr);
  assert(std::uncaught_exceptions() == 0);

  throw_from_handler = true;
  try {
    checked(-2);
    assert(false);
  } catch (const ViolationThrown &e) {
    assert(e.id == 2);
    assert(saw_predicate_exception);
    assert(std::uncaught_exceptions() == 0);
    assert(Tracked::alive == 0);
    try {
      std::rethrow_exception(std::current_exception());
    } catch (const ViolationThrown &again) {
      assert(again.id == 2);
    }
  }
  assert(std::current_exception() == nullptr);
  assert(Tracked::alive == 0);
}
