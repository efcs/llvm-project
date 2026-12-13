// RUN: %clangxx -std=c++26 %s -fcontracts -O2 -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
// RUN: %t
// Generated from a contract-feature cross-product specification.
//
// Contract assertions met during a notional or manifestly constant evaluation.
//
// A contract assertion met while evaluating an initializer, an array
// bound or a required constant is evaluated, but what is reported depends on the
// rest of the evaluation.  A false predicate, or one that is not a core constant
// expression, is a contract violation ([basic.contract.eval]); it is recorded
// and evaluation continues.  If the evaluation outside the predicates then
// completes as a constant, each recorded violation is reported: an error under a
// terminating semantic, a warning under observe, once at its own assertion.  If it
// does not complete, everything recorded is discarded -- the variable is
// initialized at run time (an array bound becomes a VLA), or a required constant
// is simply not constant -- and the predicates are evaluated at run time.
//
// A braced initializer that can narrow is judged the same way: constant apart
// from its predicates, it is a constant judged on its value (a value that does
// not fit is also a narrowing error) and its contract violations are reported;
// otherwise it narrows from a non-constant.  A conversion that cannot narrow,
// and any evaluation that is not manifestly constant-evaluated, reports
// nothing at compile time, at any phase.
//
// Each cell sequences two assertions, each true, false, never constant, constant
// only for a known argument, or reading the argument, against a body that is
// constant, reads the argument, or is never constant, in contexts that decide
// by notional evaluation, that require a constant, that narrow, or that are not
// manifestly constant-evaluated at all; further cells cover particular shapes
// (returned calls, aggregate members, braced initializers, member initializers
// and default arguments).  Every compile cell is checked at the syntax phase and
// through code generation at -O0 and -O2, and each report is expected exactly as
// many times as marked -- once, unless one assertion is reached from several
// constructs.  The run cells check the run-time half: where the evaluation is
// not constant, or not manifestly constant-evaluated, the violations are still
// reported at run time, once each.
//
// Each cell names its construct and the semantic it is checked under.

#include <contracts>

int violations = 0;

void
handle_contract_violation (const std::contracts::contract_violation &)
{
  ++violations;
}

bool
rt ()
{
  return true;
}

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second never constant (calls a non-constexpr function); the body is not constant, so a const local is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_const_local_F_NC {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_const_local_F_NC

// --------------------------------------------------------------------------
// Two preconditions, the first never constant (calls a non-constexpr function), the second false; the body is not constant, so a const local is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_const_local_NC_F {
constexpr int
f (const int &v)
  pre (rt ())
  pre (false)
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_const_local_NC_F

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second false; the body is not constant, so a const local is initialized at run time and the predicates are evaluated there: 2 violations reported.
// --------------------------------------------------------------------------
namespace run_const_local_F_F {
constexpr int
f (const int &v)
  pre (false)
  pre (false)
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 2 ? 0 : 2;
}
}  // namespace run_const_local_F_F

// --------------------------------------------------------------------------
// Two preconditions, the first true, the second never constant (calls a non-constexpr function); the body is not constant, so a const local is initialized at run time and the predicates are evaluated there: 0 violations reported.
// --------------------------------------------------------------------------
namespace run_const_local_T_NC {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 0 ? 0 : 2;
}
}  // namespace run_const_local_T_NC

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second never constant (calls a non-constexpr function); the body is not constant, so a static local is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_static_local_F_NC {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  static int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_static_local_F_NC

// --------------------------------------------------------------------------
// Two preconditions, the first never constant (calls a non-constexpr function), the second false; the body is not constant, so a static local is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_static_local_NC_F {
constexpr int
f (const int &v)
  pre (rt ())
  pre (false)
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  static int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_static_local_NC_F

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second false; the body is not constant, so a static local is initialized at run time and the predicates are evaluated there: 2 violations reported.
// --------------------------------------------------------------------------
namespace run_static_local_F_F {
constexpr int
f (const int &v)
  pre (false)
  pre (false)
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  static int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 2 ? 0 : 2;
}
}  // namespace run_static_local_F_F

// --------------------------------------------------------------------------
// Two preconditions, the first true, the second never constant (calls a non-constexpr function); the body is not constant, so a static local is initialized at run time and the predicates are evaluated there: 0 violations reported.
// --------------------------------------------------------------------------
namespace run_static_local_T_NC {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  static int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 0 ? 0 : 2;
}
}  // namespace run_static_local_T_NC

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second never constant (calls a non-constexpr function); the body is not constant, so a non-const automatic local (not manifestly constant-evaluated) is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_F_NC {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_auto_nonconst_F_NC

// --------------------------------------------------------------------------
// Two preconditions, the first never constant (calls a non-constexpr function), the second false; the body is not constant, so a non-const automatic local (not manifestly constant-evaluated) is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_NC_F {
constexpr int
f (const int &v)
  pre (rt ())
  pre (false)
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_auto_nonconst_NC_F

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second false; the body is not constant, so a non-const automatic local (not manifestly constant-evaluated) is initialized at run time and the predicates are evaluated there: 2 violations reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_F_F {
constexpr int
f (const int &v)
  pre (false)
  pre (false)
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 2 ? 0 : 2;
}
}  // namespace run_auto_nonconst_F_F

// --------------------------------------------------------------------------
// Two preconditions, the first true, the second never constant (calls a non-constexpr function); the body is not constant, so a non-const automatic local (not manifestly constant-evaluated) is initialized at run time and the predicates are evaluated there: 0 violations reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_T_NC {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 0 ? 0 : 2;
}
}  // namespace run_auto_nonconst_T_NC

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second never constant (calls a non-constexpr function); the body is not constant, so a namespace-scope variable (constant or dynamic initialization) is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_ns_nonconst_F_NC {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int g = 1;
int before_k = violations;
int k = f (g);
int after_k = violations;

int
check ()
{
  int before = violations - (after_k - before_k);
  if (k != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_ns_nonconst_F_NC

// --------------------------------------------------------------------------
// Two preconditions, the first never constant (calls a non-constexpr function), the second false; the body is not constant, so a namespace-scope variable (constant or dynamic initialization) is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_ns_nonconst_NC_F {
constexpr int
f (const int &v)
  pre (rt ())
  pre (false)
{
  return rt () ? 1 : 1;
}

int g = 1;
int before_k = violations;
int k = f (g);
int after_k = violations;

int
check ()
{
  int before = violations - (after_k - before_k);
  if (k != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_ns_nonconst_NC_F

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second false; the body is not constant, so a namespace-scope variable (constant or dynamic initialization) is initialized at run time and the predicates are evaluated there: 2 violations reported.
// --------------------------------------------------------------------------
namespace run_ns_nonconst_F_F {
constexpr int
f (const int &v)
  pre (false)
  pre (false)
{
  return rt () ? 1 : 1;
}

int g = 1;
int before_k = violations;
int k = f (g);
int after_k = violations;

int
check ()
{
  int before = violations - (after_k - before_k);
  if (k != 1)
    return 1;
  return violations - before == 2 ? 0 : 2;
}
}  // namespace run_ns_nonconst_F_F

// --------------------------------------------------------------------------
// Two preconditions, the first true, the second never constant (calls a non-constexpr function); the body is not constant, so a namespace-scope variable (constant or dynamic initialization) is initialized at run time and the predicates are evaluated there: 0 violations reported.
// --------------------------------------------------------------------------
namespace run_ns_nonconst_T_NC {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int g = 1;
int before_k = violations;
int k = f (g);
int after_k = violations;

int
check ()
{
  int before = violations - (after_k - before_k);
  if (k != 1)
    return 1;
  return violations - before == 0 ? 0 : 2;
}
}  // namespace run_ns_nonconst_T_NC

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second never constant (calls a non-constexpr function); the body is constant, but a non-const automatic local (not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_F_NC_const {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_auto_nonconst_F_NC_const

// --------------------------------------------------------------------------
// Two preconditions, the first never constant (calls a non-constexpr function), the second false; the body is constant, but a non-const automatic local (not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_NC_F_const {
constexpr int
f (const int &v)
  pre (rt ())
  pre (false)
{
  return 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_auto_nonconst_NC_F_const

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second false; the body is constant, but a non-const automatic local (not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 2 violations reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_F_F_const {
constexpr int
f (const int &v)
  pre (false)
  pre (false)
{
  return 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 2 ? 0 : 2;
}
}  // namespace run_auto_nonconst_F_F_const

// --------------------------------------------------------------------------
// Two preconditions, the first true, the second never constant (calls a non-constexpr function); the body is constant, but a non-const automatic local (not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 0 violations reported.
// --------------------------------------------------------------------------
namespace run_auto_nonconst_T_NC_const {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())
{
  return 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 0 ? 0 : 2;
}
}  // namespace run_auto_nonconst_T_NC_const

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second never constant (calls a non-constexpr function); the body is constant, but a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_widen_F_NC_const {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return 1;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_widen_F_NC_const

// --------------------------------------------------------------------------
// Two preconditions, the first never constant (calls a non-constexpr function), the second false; the body is constant, but a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_widen_NC_F_const {
constexpr int
f (const int &v)
  pre (rt ())
  pre (false)
{
  return 1;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_widen_NC_F_const

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second false; the body is constant, but a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 2 violations reported.
// --------------------------------------------------------------------------
namespace run_widen_F_F_const {
constexpr int
f (const int &v)
  pre (false)
  pre (false)
{
  return 1;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 2 ? 0 : 2;
}
}  // namespace run_widen_F_F_const

// --------------------------------------------------------------------------
// Two preconditions, the first true, the second never constant (calls a non-constexpr function); the body is constant, but a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated) is not manifestly constant-evaluated, so nothing is reported at compile time and the predicates are evaluated at run time: 0 violations reported.
// --------------------------------------------------------------------------
namespace run_widen_T_NC_const {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())
{
  return 1;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 0 ? 0 : 2;
}
}  // namespace run_widen_T_NC_const

// --------------------------------------------------------------------------
// A constexpr function calls one whose precondition is false for its argument, and is never called at compile time: nothing is manifestly constant-evaluated, so nothing is reported.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_never_called {
constexpr int
c (int v)
  pre (v > 5)
{
  return v;
}

constexpr int
h ()
{
  return c (1);
}

int
check ()
{
  int before = violations;
  if (h () != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_never_called

// --------------------------------------------------------------------------
// A returned call with a false precondition, which code generation may fold: not manifestly constant-evaluated.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_ret_call {
constexpr int
f (int v)
  pre (v > 5)
{
  return v;
}

int
r1 ()
{
  return f (0);
}

int
check ()
{
  int before = violations;
  if (r1 () != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_ret_call

// --------------------------------------------------------------------------
// A returned expression containing a call with a false precondition: not manifestly constant-evaluated.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_ret_call_plus {
constexpr int
f (int v)
  pre (v > 5)
{
  return v;
}

int
r2 ()
{
  return f (0) + 1;
}

int
check ()
{
  int before = violations;
  if (r2 () != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_ret_call_plus

// --------------------------------------------------------------------------
// An automatic local initialized from a constexpr function whose body calls one with a false precondition: not manifestly constant-evaluated.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_init_from_caller {
constexpr int
f (int v)
  pre (v > 5)
{
  return v;
}

constexpr int
k ()
{
  return f (0);
}

int
r3 ()
{
  int b = k ();
  return b;
}

int
check ()
{
  int before = violations;
  if (r3 () != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_init_from_caller

// --------------------------------------------------------------------------
// A returned call to a constexpr function whose body calls one with a false precondition, however often it is folded: not manifestly constant-evaluated.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_ret_caller {
constexpr int
f (int v)
  pre (v > 5)
{
  return v;
}

constexpr int
k ()
{
  return f (0);
}

int
r4 ()
{
  return k ();
}

int
check ()
{
  int before = violations;
  if (r4 () != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_ret_caller

// --------------------------------------------------------------------------
// An automatic local initialized from a call with a false precondition: not manifestly constant-evaluated.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_auto_call {
constexpr int
f (int v)
  pre (v > 5)
{
  return v;
}

int
r0 ()
{
  int x = f (0);
  return x;
}

int
check ()
{
  int before = violations;
  if (r0 () != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_auto_call

// --------------------------------------------------------------------------
// An automatic aggregate whose reference member binds a call that completes apart from its not-constant precondition: the temporary's initialization is not manifestly constant-evaluated, and binding a reference cannot narrow, so nothing is reported.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_agg_ref_member {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)
{
  return o;
}

struct SR
{
  const int &m;
};

int
use (const R &r)
{
  SR s{nc (r, 0)};
  return s.m;
}

int
check ()
{
  R r{0};
  int before = violations;
  if (use (r) != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_agg_ref_member

// --------------------------------------------------------------------------
// A widening braced initializer (int to long) from a call that completes apart from its not-constant precondition: cannot narrow, so nothing is evaluated for it, and nothing is reported.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_brace_widen {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)
{
  return o;
}

long
use (const R &r)
{
  long x{nc (r, 0)};
  return x;
}

int
check ()
{
  R r{0};
  int before = violations;
  if (use (r) != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_brace_widen

// --------------------------------------------------------------------------
// A braced initializer of the same type (int) from that call: cannot narrow, nothing reported.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_brace_same {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)
{
  return o;
}

int
use (const R &r)
{
  int x{nc (r, 0)};
  return x;
}

int
check ()
{
  R r{0};
  int before = violations;
  if (use (r) != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_brace_same

// --------------------------------------------------------------------------
// A float to double braced initializer from such a call: cannot narrow, nothing reported.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_brace_float_double {
struct R
{
  int n;
};

constexpr float
ncf (const R &r, float o)
  pre (o < r.n)
{
  return o;
}

double
use (const R &r)
{
  double x{ncf (r, 0.5f)};
  return x;
}

int
check ()
{
  R r{0};
  int before = violations;
  if (use (r) != 0.5)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_brace_float_double

// --------------------------------------------------------------------------
// An aggregate's int member braced-initialized from such a call: cannot narrow, nothing reported.  At run time, with a violating argument: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_shape_brace_agg_int {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)
{
  return o;
}

struct A
{
  int c;
};

int
use (const R &r)
{
  A a{nc (r, 0)};
  return a.c;
}

int
check ()
{
  R r{0};
  int before = violations;
  if (use (r) != 0)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_shape_brace_agg_int

int
main()
{
  if (int rc = run_const_local_F_NC::check ())
    return 1 * 100 + rc;
  if (int rc = run_const_local_NC_F::check ())
    return 2 * 100 + rc;
  if (int rc = run_const_local_F_F::check ())
    return 3 * 100 + rc;
  if (int rc = run_const_local_T_NC::check ())
    return 4 * 100 + rc;
  if (int rc = run_static_local_F_NC::check ())
    return 5 * 100 + rc;
  if (int rc = run_static_local_NC_F::check ())
    return 6 * 100 + rc;
  if (int rc = run_static_local_F_F::check ())
    return 7 * 100 + rc;
  if (int rc = run_static_local_T_NC::check ())
    return 8 * 100 + rc;
  if (int rc = run_auto_nonconst_F_NC::check ())
    return 9 * 100 + rc;
  if (int rc = run_auto_nonconst_NC_F::check ())
    return 10 * 100 + rc;
  if (int rc = run_auto_nonconst_F_F::check ())
    return 11 * 100 + rc;
  if (int rc = run_auto_nonconst_T_NC::check ())
    return 12 * 100 + rc;
  if (int rc = run_ns_nonconst_F_NC::check ())
    return 13 * 100 + rc;
  if (int rc = run_ns_nonconst_NC_F::check ())
    return 14 * 100 + rc;
  if (int rc = run_ns_nonconst_F_F::check ())
    return 15 * 100 + rc;
  if (int rc = run_ns_nonconst_T_NC::check ())
    return 16 * 100 + rc;
  if (int rc = run_auto_nonconst_F_NC_const::check ())
    return 17 * 100 + rc;
  if (int rc = run_auto_nonconst_NC_F_const::check ())
    return 18 * 100 + rc;
  if (int rc = run_auto_nonconst_F_F_const::check ())
    return 19 * 100 + rc;
  if (int rc = run_auto_nonconst_T_NC_const::check ())
    return 20 * 100 + rc;
  if (int rc = run_widen_F_NC_const::check ())
    return 21 * 100 + rc;
  if (int rc = run_widen_NC_F_const::check ())
    return 22 * 100 + rc;
  if (int rc = run_widen_F_F_const::check ())
    return 23 * 100 + rc;
  if (int rc = run_widen_T_NC_const::check ())
    return 24 * 100 + rc;
  if (int rc = run_shape_never_called::check ())
    return 25 * 100 + rc;
  if (int rc = run_shape_ret_call::check ())
    return 26 * 100 + rc;
  if (int rc = run_shape_ret_call_plus::check ())
    return 27 * 100 + rc;
  if (int rc = run_shape_init_from_caller::check ())
    return 28 * 100 + rc;
  if (int rc = run_shape_ret_caller::check ())
    return 29 * 100 + rc;
  if (int rc = run_shape_auto_call::check ())
    return 30 * 100 + rc;
  if (int rc = run_shape_agg_ref_member::check ())
    return 31 * 100 + rc;
  if (int rc = run_shape_brace_widen::check ())
    return 32 * 100 + rc;
  if (int rc = run_shape_brace_same::check ())
    return 33 * 100 + rc;
  if (int rc = run_shape_brace_float_double::check ())
    return 34 * 100 + rc;
  if (int rc = run_shape_brace_agg_int::check ())
    return 35 * 100 + rc;
  return 0;
}

// REQUIRES: contracts-libcxx, native
