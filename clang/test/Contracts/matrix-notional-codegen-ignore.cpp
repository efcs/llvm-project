// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -O0 -emit-llvm -o /dev/null -verify %s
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
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_NC_u_const_ignore {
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
  const int k = f (p);
  static_assert (k == 1);
  return k;
}
}  // namespace const_local_pp_F_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_F_u_const_ignore {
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
  const int k = f (p);
  static_assert (k == 1);
  return k;
}
}  // namespace const_local_pp_NR_F_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_NC_u_const_ignore {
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
  const int k = f (p);
  static_assert (k == 1);
  return k;
}
}  // namespace const_local_pp_NR_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a const local, under ignore.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_NC_u_reads_ignore {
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
}  // namespace const_local_pp_F_NC_u_reads_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_NC_u_const_ignore {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return 1;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_F_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_F_u_const_ignore {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return 1;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_NR_F_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_NC_u_const_ignore {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())
{
  return 1;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_NR_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under ignore.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_NC_u_reads_ignore {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return v;
}

int g = 1;
int k = f (g);
}  // namespace ns_nonconst_pp_F_NC_u_reads_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_F_NC_u_const_ignore {
constexpr int
f (const int &v)
  pre (false)
  pre (rt ())
{
  return 1;
}

int g = 1;
constexpr int k = f (g);
}  // namespace constexpr_var_pp_F_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NR_F_u_const_ignore {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (false)
{
  return 1;
}

int g = 1;
constexpr int k = f (g);
}  // namespace constexpr_var_pp_NR_F_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NR_NC_u_const_ignore {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())
{
  return 1;
}

int g = 1;
constexpr int k = f (g);
}  // namespace constexpr_var_pp_NR_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_NC_u_const_ignore {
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
  char a[f (p)];
  static_assert (sizeof a == 1);
  return sizeof a;
}
}  // namespace vla_pp_F_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_F_u_const_ignore {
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
  char a[f (p)];
  static_assert (sizeof a == 1);
  return sizeof a;
}
}  // namespace vla_pp_NR_F_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_NC_u_const_ignore {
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
  char a[f (p)];
  static_assert (sizeof a == 1);
  return sizeof a;
}
}  // namespace vla_pp_NR_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_NC_u_const_ignore {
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
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_F_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_F_u_const_ignore {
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
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_NR_F_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under ignore.
// The evaluation completes with no contract violation.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_NC_u_const_ignore {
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
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_NR_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_NC_u_const_ignore {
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
}  // namespace auto_nonconst_pp_F_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NR_F_u_const_ignore {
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
}  // namespace auto_nonconst_pp_NR_F_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_NR_NC_u_const_ignore {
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
}  // namespace auto_nonconst_pp_NR_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a non-const automatic local (not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace auto_nonconst_pp_F_NC_u_reads_ignore {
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
}  // namespace auto_nonconst_pp_F_NC_u_reads_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_NC_u_const_ignore {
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
}  // namespace widen_pp_F_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NR_F_u_const_ignore {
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
}  // namespace widen_pp_NR_F_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_NR_NC_u_const_ignore {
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
}  // namespace widen_pp_NR_NC_u_const_ignore

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a long local (widening: cannot narrow, not manifestly constant-evaluated), under ignore.
// Not manifestly constant-evaluated, so nothing is diagnosed at compile time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace widen_pp_F_NC_u_reads_ignore {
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
}  // namespace widen_pp_F_NC_u_reads_ignore

// --------------------------------------------------------------------------
// A constexpr function calls one whose precondition is false for its argument, and is never called at compile time: nothing is manifestly constant-evaluated, so nothing is reported.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_never_called_ignore {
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
}  // namespace shape_never_called_ignore

// --------------------------------------------------------------------------
// A returned call with a false precondition, which code generation may fold: not manifestly constant-evaluated.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_ret_call_ignore {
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
}  // namespace shape_ret_call_ignore

// --------------------------------------------------------------------------
// A returned expression containing a call with a false precondition: not manifestly constant-evaluated.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_ret_call_plus_ignore {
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
}  // namespace shape_ret_call_plus_ignore

// --------------------------------------------------------------------------
// An automatic local initialized from a constexpr function whose body calls one with a false precondition: not manifestly constant-evaluated.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_init_from_caller_ignore {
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
}  // namespace shape_init_from_caller_ignore

// --------------------------------------------------------------------------
// A returned call to a constexpr function whose body calls one with a false precondition, however often it is folded: not manifestly constant-evaluated.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_ret_caller_ignore {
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
}  // namespace shape_ret_caller_ignore

// --------------------------------------------------------------------------
// An automatic local initialized from a call with a false precondition: not manifestly constant-evaluated.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_auto_call_ignore {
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
}  // namespace shape_auto_call_ignore

// --------------------------------------------------------------------------
// A constexpr aggregate whose initializer calls a function with a false precondition, then a returned read of its member: reported once, at the initializer's evaluation; the read adds nothing.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_agg_member_read_ignore {
constexpr int
f (int v)
  pre (v > 5)
{
  return v;
}

struct S
{
  int a, b;
};

constexpr S v7{f (0), 1};

int
g ()
{
  return v7.a;
}
}  // namespace shape_agg_member_read_ignore

// --------------------------------------------------------------------------
// An automatic aggregate whose reference member binds a call that completes apart from its not-constant precondition: the temporary's initialization is not manifestly constant-evaluated, and binding a reference cannot narrow, so nothing is reported.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_agg_ref_member_ignore {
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
}  // namespace shape_agg_ref_member_ignore

// --------------------------------------------------------------------------
// A widening braced initializer (int to long) from a call that completes apart from its not-constant precondition: cannot narrow, so nothing is evaluated for it, and nothing is reported.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_widen_ignore {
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
}  // namespace shape_brace_widen_ignore

// --------------------------------------------------------------------------
// A braced initializer of the same type (int) from that call: cannot narrow, nothing reported.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_same_ignore {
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
}  // namespace shape_brace_same_ignore

// --------------------------------------------------------------------------
// A float to double braced initializer from such a call: cannot narrow, nothing reported.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_float_double_ignore {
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
}  // namespace shape_brace_float_double_ignore

// --------------------------------------------------------------------------
// An aggregate's int member braced-initialized from such a call: cannot narrow, nothing reported.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_agg_int_ignore {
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
}  // namespace shape_brace_agg_int_ignore

// --------------------------------------------------------------------------
// An initializer_list<int> from such a call: the backing array's initialization is not manifestly constant-evaluated and int cannot narrow, so nothing is reported.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_il_int_ignore {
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
}  // namespace shape_brace_il_int_ignore

// --------------------------------------------------------------------------
// A narrowing braced initializer (int to char) whose source completes apart from its not-constant precondition: a constant whose value fits, and the contract reported once, as the array bound beside it.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_brace_nc_ignore {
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
  char x{nc (r, 1)};
  return x;
}
}  // namespace shape_m9_brace_nc_ignore

// --------------------------------------------------------------------------
// The same call as an array bound: a constant bound, and the contract reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_bound_nc_ignore {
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
  char a[nc (r, 1)];
  return sizeof a;
}
}  // namespace shape_m9_bound_nc_ignore

// --------------------------------------------------------------------------
// A narrowing braced initializer from a call whose precondition is false: a constant whose value fits, the contract reported once, as the array bound beside it.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_brace_false_ignore {
constexpr int
fl (int v)
  pre (v > 5)
{
  return v;
}

int
use ()
{
  char x{fl (1)};
  return x;
}
}  // namespace shape_m9_brace_false_ignore

// --------------------------------------------------------------------------
// The same call as an array bound: a constant bound, the contract reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_bound_false_ignore {
constexpr int
fl (int v)
  pre (v > 5)
{
  return v;
}

int
use ()
{
  char a[fl (1)];
  return sizeof a;
}
}  // namespace shape_m9_bound_false_ignore

// --------------------------------------------------------------------------
// An int to float braced initializer from a call that completes apart from its not-constant precondition: a constant that fits, the contract reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_float_nc_ignore {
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
  float x{nc (r, 1)};
  return x;
}
}  // namespace shape_brace_float_nc_ignore

// --------------------------------------------------------------------------
// A functional cast char{...} of such a call: reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_cast_nc_ignore {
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
  char x = char{nc (r, 1)};
  return x;
}
}  // namespace shape_brace_cast_nc_ignore

// --------------------------------------------------------------------------
// An aggregate's char member braced-initialized from such a call: reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_agg_char_nc_ignore {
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
  char c;
};

int
use (const R &r)
{
  A a{nc (r, 1)};
  return a.c;
}
}  // namespace shape_brace_agg_char_nc_ignore

// --------------------------------------------------------------------------
// An initializer_list<char> from such a call: the element's narrowing check reports once; the backing array's initialization adds nothing.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_il_char_nc_ignore {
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
  std::initializer_list<char> l{nc (r, 1)};
  return *l.begin ();
}
}  // namespace shape_brace_il_char_nc_ignore

// --------------------------------------------------------------------------
// A constexpr char variable braced-initialized from a call whose precondition is false: reported once (the narrowing check and the variable's own evaluation are not two reports).  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_constexpr_false_ignore {
constexpr int
fl (int v)
  pre (v > 5)
{
  return v;
}

int
use ()
{
  constexpr char x{fl (1)};
  return x;
}
}  // namespace shape_brace_constexpr_false_ignore

// --------------------------------------------------------------------------
// A template argument char{...} of a call whose precondition is false: reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_targ_false_ignore {
constexpr int
fl (int v)
  pre (v > 5)
{
  return v;
}

template <char>
struct X
{
};

X<char{fl (1)}> x;
}  // namespace shape_brace_targ_false_ignore

// --------------------------------------------------------------------------
// A const char local braced-initialized from a call that completes apart from its not-constant precondition: notionally constant, reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_const_local_nc_ignore {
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
  const char x{nc (r, 1)};
  return x;
}
}  // namespace shape_brace_const_local_nc_ignore

// --------------------------------------------------------------------------
// A static char local braced-initialized from a call whose precondition is false: reported once.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_static_local_false_ignore {
constexpr int
fl (int v)
  pre (v > 5)
{
  return v;
}

int
use ()
{
  static char x{fl (1)};
  return x;
}
}  // namespace shape_brace_static_local_false_ignore

// --------------------------------------------------------------------------
// A char member's default member initializer calls a function whose precondition is false, and two constexpr variables use it: the definition's narrowing check and each use are separate constructs, so three reports at the one assertion.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_nsdmi_ignore {
constexpr int
fl (int v)
  pre (v > 5)
{
  return v;
}

struct N
{
  char c{fl (1)};
};

constexpr N n1{};
constexpr N n2{};
}  // namespace shape_nsdmi_ignore

// --------------------------------------------------------------------------
// A narrowing braced initializer T{fs (5)} in a return-type SFINAE context, fs's precondition false for 5: reported once, and the substitution succeeds.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace sfinae_brace_ignore {
constexpr int
fs (int v)
  pre (v < 5)
{
  return v;
}

template <class T>
constexpr int
t (decltype (T{fs (5)}) *)
{
  return 1;
}

template <class T>
constexpr int
t (...)
{
  return 2;
}

static_assert (t<char> (nullptr) == 1);

int
pick ()
{
  return t<char> (nullptr);
}
}  // namespace sfinae_brace_ignore

// --------------------------------------------------------------------------
// An array bound T[fs (5)] in the same SFINAE position: reported once, a constant bound, and the substitution succeeds.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace sfinae_bound_ignore {
constexpr int
fs (int v)
  pre (v < 5)
{
  return v;
}

template <class T>
constexpr int
t (decltype (sizeof (T[fs (5)])) *)
{
  return 1;
}

template <class T>
constexpr int
t (...)
{
  return 2;
}

static_assert (t<char> (nullptr) == 1);

int
pick ()
{
  return t<char> (nullptr);
}
}  // namespace sfinae_bound_ignore

// --------------------------------------------------------------------------
// A template argument fs (sizeof (T) + 4) converted to char, a value that fits, in the same SFINAE position: the conversion's narrowing check and the argument's evaluation are one report, however often the substitution converts it, and the substitution succeeds.  Under ignore.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace sfinae_targ_char_ignore {
constexpr int
fs (int v)
  pre (v < 5)
{
  return v;
}

template <char>
struct XC
{
};

template <class T>
constexpr int
t (XC<fs (sizeof (T) + 4)> *)
{
  return 1;
}

template <class T>
constexpr int
t (...)
{
  return 2;
}

static_assert (t<char> (nullptr) == 1);

int
pick ()
{
  return t<char> (nullptr);
}
}  // namespace sfinae_targ_char_ignore
