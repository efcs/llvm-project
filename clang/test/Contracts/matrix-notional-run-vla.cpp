// RUN: %clangxx -std=c++26 %s -fcontracts -O0 -fcontract-evaluation-semantic=observe %libcxx_flags -o %t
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
// Two preconditions, the first false, the second never constant (calls a non-constexpr function); the body is not constant, so an array bound, where VLAs are available is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_vla_F_NC {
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
  char a[f (p)];
  return sizeof a;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_vla_F_NC

// --------------------------------------------------------------------------
// Two preconditions, the first never constant (calls a non-constexpr function), the second false; the body is not constant, so an array bound, where VLAs are available is initialized at run time and the predicates are evaluated there: 1 violation reported.
// --------------------------------------------------------------------------
namespace run_vla_NC_F {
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
  char a[f (p)];
  return sizeof a;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 1 ? 0 : 2;
}
}  // namespace run_vla_NC_F

// --------------------------------------------------------------------------
// Two preconditions, the first false, the second false; the body is not constant, so an array bound, where VLAs are available is initialized at run time and the predicates are evaluated there: 2 violations reported.
// --------------------------------------------------------------------------
namespace run_vla_F_F {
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
  char a[f (p)];
  return sizeof a;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 2 ? 0 : 2;
}
}  // namespace run_vla_F_F

// --------------------------------------------------------------------------
// Two preconditions, the first true, the second never constant (calls a non-constexpr function); the body is not constant, so an array bound, where VLAs are available is initialized at run time and the predicates are evaluated there: 0 violations reported.
// --------------------------------------------------------------------------
namespace run_vla_T_NC {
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
  char a[f (p)];
  return sizeof a;
}

int
check ()
{
  int before = violations;
  if (use (1) != 1)
    return 1;
  return violations - before == 0 ? 0 : 2;
}
}  // namespace run_vla_T_NC

int
main()
{
  if (int rc = run_vla_F_NC::check ())
    return 1 * 100 + rc;
  if (int rc = run_vla_NC_F::check ())
    return 2 * 100 + rc;
  if (int rc = run_vla_F_F::check ())
    return 3 * 100 + rc;
  if (int rc = run_vla_T_NC::check ())
    return 4 * 100 + rc;
  return 0;
}

// REQUIRES: contracts-libcxx, native
