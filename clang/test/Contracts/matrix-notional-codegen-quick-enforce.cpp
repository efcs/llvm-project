// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -O0 -emit-llvm -o /dev/null -verify %s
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

// expected-no-diagnostics
bool rt ();
bool rt ();

// The library's shape, so that no header is needed (Clang's -cc1 has none);
// it also declares libstdc++'s private (pointer, size) constructor.
namespace std
{
template <class E>
class initializer_list
{
  const E *b;
  decltype (sizeof 0) n;
  constexpr initializer_list (const E *b, decltype (sizeof 0) n)
    : b (b), n (n) {}
public:
  constexpr initializer_list () : b (nullptr), n (0) {}
  constexpr const E *begin () const { return b; }
  constexpr const E *end () const { return b + n; }
};
}

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_T_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);
  static_assert (k == 1);
  return k;
}
}  // namespace const_local_pp_T_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_CD_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);
  static_assert (k == 1);
  return k;
}
}  // namespace const_local_pp_CD_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return v;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pp_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return v;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())
{
  return v;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pp_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_T_T_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return v;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pp_T_T_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_NC_k_rt_quick_enforce {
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
  const int k = f (1);
  return k;
}
}  // namespace const_local_pp_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NC_F_k_rt_quick_enforce {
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
  const int k = f (1);
  return k;
}
}  // namespace const_local_pp_NC_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_F_k_rt_quick_enforce {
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
  const int k = f (1);
  return k;
}
}  // namespace const_local_pp_F_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_T_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return 1;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_T_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_CD_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (v == 1 || rt ())
{
  return 1;
}

int g = 1;
int k = f (1);
}  // namespace ns_nonconst_pp_CD_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return v;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return v;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())
{
  return v;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_T_T_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return v;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_T_T_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_NC_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

int g = 1;
int k = f (1);
}  // namespace ns_nonconst_pp_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NC_F_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())
  pre (false)
{
  return rt () ? 1 : 1;
}

int g = 1;
int k = f (1);
}  // namespace ns_nonconst_pp_NC_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_F_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (false)
{
  return rt () ? 1 : 1;
}

int g = 1;
int k = f (1);
}  // namespace ns_nonconst_pp_F_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_T_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return 1;
}

int g = 1;
constexpr int k = f (g);
}  // namespace constexpr_var_pp_T_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_CD_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (v == 1 || rt ())
{
  return 1;
}

int g = 1;
constexpr int k = f (1);
}  // namespace constexpr_var_pp_CD_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_T_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  static_assert (sizeof a == 1);
  return sizeof a;
}
}  // namespace vla_pp_T_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_CD_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  static_assert (sizeof a == 1);
  return sizeof a;
}
}  // namespace vla_pp_CD_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_T_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_T_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_CD_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  char k{f (1)};
  return k;
}
}  // namespace narrow_pp_CD_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_T_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}
}  // namespace auto_nonconst_pp_T_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_T_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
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
}  // namespace auto_nonconst_pp_T_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_T_NC_u_const_quick_enforce {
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
}  // namespace auto_nonconst_pp_T_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}
}  // namespace auto_nonconst_pp_F_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_F_u_const_quick_enforce {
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
}  // namespace auto_nonconst_pp_F_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_NC_u_const_quick_enforce {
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
}  // namespace auto_nonconst_pp_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second true; the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NR_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  int k = f (p);
  return k;
}
}  // namespace auto_nonconst_pp_NR_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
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
}  // namespace auto_nonconst_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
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
}  // namespace auto_nonconst_pp_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second false; the body is constant.  Called with the constant 1, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_CD_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (false)
{
  return 1;
}

int
use (int p)
{
  int k = f (1);
  return k;
}
}  // namespace auto_nonconst_pp_CD_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  int k = f (1);
  return k;
}
}  // namespace auto_nonconst_pp_F_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_CD_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (rt ())
{
  return 1;
}

int
use (int p)
{
  int k = f (1);
  return k;
}
}  // namespace auto_nonconst_pp_CD_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return v;
}

int
use (int p)
{
  int k = f (p);
  return k;
}
}  // namespace auto_nonconst_pp_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return v;
}

int
use (int p)
{
  int k = f (p);
  return k;
}
}  // namespace auto_nonconst_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NR_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())
{
  return v;
}

int
use (int p)
{
  int k = f (p);
  return k;
}
}  // namespace auto_nonconst_pp_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_T_T_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return v;
}

int
use (int p)
{
  int k = f (p);
  return k;
}
}  // namespace auto_nonconst_pp_T_T_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_NC_k_rt_quick_enforce {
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
  int k = f (1);
  return k;
}
}  // namespace auto_nonconst_pp_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NC_F_k_rt_quick_enforce {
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
  int k = f (1);
  return k;
}
}  // namespace auto_nonconst_pp_NC_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in a non-const automatic local (not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_F_k_rt_quick_enforce {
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
  int k = f (1);
  return k;
}
}  // namespace auto_nonconst_pp_F_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_T_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}
}  // namespace widen_pp_T_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_T_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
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
}  // namespace widen_pp_T_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_T_NC_u_const_quick_enforce {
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
}  // namespace widen_pp_T_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}
}  // namespace widen_pp_F_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_F_u_const_quick_enforce {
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
}  // namespace widen_pp_F_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_NC_u_const_quick_enforce {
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
}  // namespace widen_pp_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second true; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NR_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (true)
{
  return 1;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}
}  // namespace widen_pp_NR_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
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
}  // namespace widen_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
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
}  // namespace widen_pp_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second false; the body is constant.  Called with the constant 1, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_CD_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (false)
{
  return 1;
}

int
use (int p)
{
  long k{f (1)};
  return k;
}
}  // namespace widen_pp_CD_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  long k{f (1)};
  return k;
}
}  // namespace widen_pp_F_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_CD_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (rt ())
{
  return 1;
}

int
use (int p)
{
  long k{f (1)};
  return k;
}
}  // namespace widen_pp_CD_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return v;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}
}  // namespace widen_pp_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return v;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}
}  // namespace widen_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NR_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())
{
  return v;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}
}  // namespace widen_pp_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_T_T_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return v;
}

int
use (int p)
{
  long k{f (p)};
  return k;
}
}  // namespace widen_pp_T_T_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_NC_k_rt_quick_enforce {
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
  long k{f (1)};
  return k;
}
}  // namespace widen_pp_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NC_F_k_rt_quick_enforce {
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
  long k{f (1)};
  return k;
}
}  // namespace widen_pp_NC_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under quick_enforce.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_F_k_rt_quick_enforce {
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
  long k{f (1)};
  return k;
}
}  // namespace widen_pp_F_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_F_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
{
  int x = v;
  contract_assert (rt ());
  return x;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pa_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
{
  int x = v;
  contract_assert (false);
  return x;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pa_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_NR_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
{
  int x = v;
  contract_assert (rt ());
  return x;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pa_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_F_NC_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
{
  int x = rt () ? 1 : 1;
  contract_assert (rt ());
  return x;
}

int
use (int p)
{
  const int k = f (1);
  return k;
}
}  // namespace const_local_pa_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_CD_NC_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
{
  int x = rt () ? 1 : 1;
  contract_assert (rt ());
  return x;
}

int
use (int p)
{
  const int k = f (1);
  return k;
}
}  // namespace const_local_pa_CD_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_F_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  post (r: rt ())
{
  return v;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pq_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  post (r: false)
{
  return v;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pq_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_NR_NC_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  post (r: rt ())
{
  return v;
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_pq_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_F_NC_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (false)
  post (r: rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  const int k = f (1);
  return k;
}
}  // namespace const_local_pq_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_CD_NC_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  post (r: rt ())
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  const int k = f (1);
  return k;
}
}  // namespace const_local_pq_CD_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_F_NC_u_reads_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())
{
  return v;
}

constexpr int
f (const int &v)
  pre (false)
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_nest_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_NR_F_u_reads_quick_enforce {
constexpr int
inner (const int &v)
  pre (false)
{
  return v;
}

constexpr int
f (const int &v)
  pre (v > 0)
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_nest_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_NR_NC_u_reads_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())
{
  return v;
}

constexpr int
f (const int &v)
  pre (v > 0)
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (p);
  return k;
}
}  // namespace const_local_nest_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_F_NC_k_rt_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

constexpr int
f (const int &v)
  pre (false)
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (1);
  return k;
}
}  // namespace const_local_nest_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_CD_NC_k_rt_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())
{
  return rt () ? 1 : 1;
}

constexpr int
f (const int &v)
  pre (v == 1 || rt ())
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (1);
  return k;
}
}  // namespace const_local_nest_CD_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a static local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace static_local_pp_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return v;
}

int
use (int p)
{
  static int k = f (p);
  return k;
}
}  // namespace static_local_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body calls a non-constexpr function.  Called with the constant 1, in a static local, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace static_local_pp_T_T_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return rt () ? 1 : 1;
}

int
use (int p)
{
  static int k = f (1);
  return k;
}
}  // namespace static_local_pp_T_T_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a namespace-scope const variable, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_const_pp_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return v;
}

int g = 1;
const int k = f (g);
}  // namespace ns_const_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body calls a non-constexpr function.  Called with the constant 1, in a namespace-scope const variable, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_const_pp_T_T_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return rt () ? 1 : 1;
}

int g = 1;
const int k = f (1);
}  // namespace ns_const_pp_T_T_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a thread_local variable, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace thread_local_pp_NR_F_u_reads_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return v;
}

int g = 1;
thread_local int k = f (g);
}  // namespace thread_local_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body calls a non-constexpr function.  Called with the constant 1, in a thread_local variable, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace thread_local_pp_T_T_k_rt_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (true)
{
  return rt () ? 1 : 1;
}

int g = 1;
thread_local int k = f (1);
}  // namespace thread_local_pp_T_T_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A constexpr function calls one whose precondition is false for its argument, and is never called at compile time: nothing is manifestly constant-evaluated, so nothing is reported.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_never_called_quick_enforce {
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
}  // namespace shape_never_called_quick_enforce

// --------------------------------------------------------------------------
// A returned call with a false precondition, which code generation may fold: not manifestly constant-evaluated.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_ret_call_quick_enforce {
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
}  // namespace shape_ret_call_quick_enforce

// --------------------------------------------------------------------------
// A returned expression containing a call with a false precondition: not manifestly constant-evaluated.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_ret_call_plus_quick_enforce {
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
}  // namespace shape_ret_call_plus_quick_enforce

// --------------------------------------------------------------------------
// An automatic local initialized from a constexpr function whose body calls one with a false precondition: not manifestly constant-evaluated.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_init_from_caller_quick_enforce {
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
}  // namespace shape_init_from_caller_quick_enforce

// --------------------------------------------------------------------------
// A returned call to a constexpr function whose body calls one with a false precondition, however often it is folded: not manifestly constant-evaluated.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_ret_caller_quick_enforce {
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
}  // namespace shape_ret_caller_quick_enforce

// --------------------------------------------------------------------------
// An automatic local initialized from a call with a false precondition: not manifestly constant-evaluated.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_auto_call_quick_enforce {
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
}  // namespace shape_auto_call_quick_enforce

// --------------------------------------------------------------------------
// An automatic aggregate whose reference member binds a call that completes apart from its not-constant precondition: the temporary's initialization is not manifestly constant-evaluated, and binding a reference cannot narrow, so nothing is reported.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_agg_ref_member_quick_enforce {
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
}  // namespace shape_agg_ref_member_quick_enforce

// --------------------------------------------------------------------------
// A widening braced initializer (int to long) from a call that completes apart from its not-constant precondition: cannot narrow, so nothing is evaluated for it, and nothing is reported.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_widen_quick_enforce {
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
}  // namespace shape_brace_widen_quick_enforce

// --------------------------------------------------------------------------
// A braced initializer of the same type (int) from that call: cannot narrow, nothing reported.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_same_quick_enforce {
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
}  // namespace shape_brace_same_quick_enforce

// --------------------------------------------------------------------------
// A float to double braced initializer from such a call: cannot narrow, nothing reported.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_float_double_quick_enforce {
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
}  // namespace shape_brace_float_double_quick_enforce

// --------------------------------------------------------------------------
// An aggregate's int member braced-initialized from such a call: cannot narrow, nothing reported.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_agg_int_quick_enforce {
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
}  // namespace shape_brace_agg_int_quick_enforce

// --------------------------------------------------------------------------
// An initializer_list<int> from such a call: the backing array's initialization is not manifestly constant-evaluated and int cannot narrow, so nothing is reported.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_il_int_quick_enforce {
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
  std::initializer_list<int> l{nc (r, 0)};
  return *l.begin ();
}
}  // namespace shape_brace_il_int_quick_enforce
