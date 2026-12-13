// RUN: %clangxx -fcontract-evaluation-semantic=enforce -std=c++26 %s -fcontracts %libcxx_flags -o %t && %t
// RUN: %clangxx -fcontract-evaluation-semantic=observe -std=c++26 %s -fcontracts %libcxx_flags -Werror -o %t && %t

// A contract condition that calls a constexpr function already called earlier
// in the same constant evaluation must still be constant.
//
// One way to get this wrong: in an implementation where a contract
// condition is evaluated under a "modifiable tracker" so that a predicate
// cannot modify objects of the enclosing evaluation, and membership of the
// modifiable set was decided by whether the object was already a key in the
// value map.  Retiring a VAR_/PARM_/RESULT_DECL leaves it in that map marked
// dead rather than removing it, so a constexpr function called once, returned
// from, and then called again from inside a contract condition was refused
// permission to write its own result, and the condition came out non-constant:
//
//   error: contract condition is not constant
//
// Clang does not reproduce it -- it has no such tracker -- so this is carried
// over as a guard, under enforce and under observe (which produced a spurious
// warning rather than an error there).
//
// Found by the BDE contracts integration, where a formatter's parse loop tests
// spec.empty() and then calls a helper asserting !spec.empty().

#include <contracts>

struct view {
  const char *p;
  unsigned len;
  constexpr bool empty() const { return len == 0; }
  constexpr char front() const { return *p; }
  constexpr void advance() { ++p; --len; }
};

// contract_assert: the caller's loop calls empty(), then this calls it again
// from the condition.
constexpr unsigned step_assert(view *v) {
  contract_assert(!v->empty());
  unsigned c = v->front() == 'x' ? 1u : 0u;
  v->advance();
  return c;
}

// Same, via a precondition.
constexpr unsigned step_pre(view *v) pre(!v->empty()) {
  unsigned c = v->front() == 'x' ? 1u : 0u;
  v->advance();
  return c;
}

// Same, via a postcondition, whose condition also calls empty() after the body
// already has.  A value parameter named in a postcondition must be const.
constexpr unsigned step_post(view *const v)
    post(r : r <= 1u && (v->empty() || !v->empty())) {
  unsigned c = v->front() == 'x' ? 1u : 0u;
  v->advance();
  return c;
}

// The driver: empty() is called in the loop condition, so by the time the
// contract's condition calls it the callee's result is already known to the
// evaluation.
template <unsigned (*STEP)(view *)>
constexpr unsigned count(const char *s, unsigned n) {
  view v{s, n};
  unsigned total = 0;
  while (!v.empty())
    total += STEP(&v);
  return total;
}

static_assert(count<step_assert>("xyx", 3) == 2);
static_assert(count<step_pre>("xyx", 3) == 2);
static_assert(count<step_post>("xyx", 3) == 2);

// A nested call one level deeper, so the reused result belongs to a frame
// further out than the condition's own caller.
constexpr bool outer_empty(const view *v) { return v->empty(); }

constexpr unsigned step_nested(view *v) {
  contract_assert(!outer_empty(v));
  v->advance();
  return 1;
}

constexpr unsigned count_nested(const char *s, unsigned n) {
  view v{s, n};
  unsigned total = 0;
  while (!outer_empty(&v))
    total += step_nested(&v);
  return total;
}

static_assert(count_nested("xyx", 3) == 3);

int main() {
  // The same functions at run time, to confirm ordinary code generation is
  // undisturbed.
  if (count<step_assert>("xyx", 3) != 2)
    __builtin_abort();
  if (count_nested("xyx", 3) != 3)
    __builtin_abort();
  return 0;
}

// REQUIRES: contracts-libcxx, native
