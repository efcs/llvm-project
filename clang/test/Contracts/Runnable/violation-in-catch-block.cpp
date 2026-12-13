// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t

// A contract violation detected inside a catch block, whose predicate
// evaluated to false, leaves the exception being handled alone: it is still
// the current exception after the violation handler returns, nothing becomes
// uncaught, and leaving the catch block destroys it as usual.  A handler that
// throws from there throws an exception the catch block can catch, after
// which the outer exception is still being handled.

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
static std::contracts::detection_mode last_mode;

void handle_contract_violation(const std::contracts::contract_violation &v) {
  ++violations;
  last_mode = v.detection_mode();
  if (throw_from_handler)
    throw ViolationThrown{violations};
}

void checked(int x) pre(x > 0) {}

int main() {
  try {
    throw Tracked();
  } catch (const Tracked &) {
    assert(Tracked::alive == 1);
    std::exception_ptr before = std::current_exception();
    assert(before != nullptr);

    checked(-1);
    assert(violations == 1);
    assert(last_mode == std::contracts::detection_mode::predicate_false);
    assert(std::uncaught_exceptions() == 0);
    assert(std::current_exception() == before);
    assert(Tracked::alive == 1);
  }
  assert(Tracked::alive == 0);
  assert(std::current_exception() == nullptr);

  throw_from_handler = true;
  try {
    throw Tracked();
  } catch (const Tracked &) {
    try {
      checked(-2);
      assert(false);
    } catch (const ViolationThrown &e) {
      assert(e.id == 2);
    }
    assert(Tracked::alive == 1);
    try {
      std::rethrow_exception(std::current_exception());
    } catch (const Tracked &) {
    }
  }
  assert(Tracked::alive == 0);
}
