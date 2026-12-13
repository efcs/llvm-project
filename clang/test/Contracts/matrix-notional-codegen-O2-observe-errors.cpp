// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -O2 -verify-ignore-unexpected=note -emit-llvm -o /dev/null -verify %s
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

bool rt ();

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under observe.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_NC_u_reads_observe {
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
  char a[f (p)];  // expected-warning {{variable length arrays in C}}
  return sizeof a;
}
}  // namespace vla_pp_F_NC_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under observe.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_F_u_reads_observe {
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
  char a[f (p)];  // expected-warning {{variable length arrays in C}}
  return sizeof a;
}
}  // namespace vla_pp_NR_F_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under observe.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_NC_u_reads_observe {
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
  char a[f (p)];  // expected-warning {{variable length arrays in C}}
  return sizeof a;
}
}  // namespace vla_pp_NR_NC_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under observe.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_T_T_u_reads_observe {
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
  char a[f (p)];  // expected-warning {{variable length arrays in C}}
  return sizeof a;
}
}  // namespace vla_pp_T_T_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in an array bound, where VLAs are available, under observe.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_NC_k_rt_observe {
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
  char a[f (1)];  // expected-warning {{variable length arrays in C}}
  return sizeof a;
}
}  // namespace vla_pp_F_NC_k_rt_observe

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in an array bound, where VLAs are available, under observe.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NC_F_k_rt_observe {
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
  char a[f (1)];  // expected-warning {{variable length arrays in C}}
  return sizeof a;
}
}  // namespace vla_pp_NC_F_k_rt_observe

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in an array bound, where VLAs are available, under observe.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_F_k_rt_observe {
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
  char a[f (1)];  // expected-warning {{variable length arrays in C}}
  return sizeof a;
}
}  // namespace vla_pp_F_F_k_rt_observe

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under observe.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_NC_u_reads_observe {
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
  char k{f (p)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return k;
}
}  // namespace narrow_pp_F_NC_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under observe.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_F_u_reads_observe {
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
  char k{f (p)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return k;
}
}  // namespace narrow_pp_NR_F_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under observe.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_NC_u_reads_observe {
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
  char k{f (p)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return k;
}
}  // namespace narrow_pp_NR_NC_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under observe.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_T_T_u_reads_observe {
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
  char k{f (p)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return k;
}
}  // namespace narrow_pp_T_T_u_reads_observe

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under observe.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_NC_k_rt_observe {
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
  char k{f (1)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return k;
}
}  // namespace narrow_pp_F_NC_k_rt_observe

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under observe.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NC_F_k_rt_observe {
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
  char k{f (1)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return k;
}
}  // namespace narrow_pp_NC_F_k_rt_observe

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under observe.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_F_k_rt_observe {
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
  char k{f (1)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return k;
}
}  // namespace narrow_pp_F_F_k_rt_observe

// --------------------------------------------------------------------------
// A narrowing braced initializer whose source completes apart from its not-constant precondition with a value that does not fit: the contract reported once and a narrowing error, under every semantic.  Under observe.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_nofit_nc_observe {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-warning {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  char x{nc (r, 1000)};  // expected-error {{constant expression evaluates to 1000 which cannot be narrowed to type}}
  return x;
}
}  // namespace shape_brace_nofit_nc_observe

// --------------------------------------------------------------------------
// A narrowing braced initializer from a call whose precondition is false and whose value does not fit: the contract reported once and a narrowing error, under every semantic.  Under observe.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_nofit_false_observe {
constexpr int
fg (int v)
  pre (v < 5)  // expected-warning {{contract failed during execution of constexpr function}}
{
  return v;
}

int
use ()
{
  char x{fg (1000)};  // expected-error {{constant expression evaluates to 1000 which cannot be narrowed to type}}
  return x;
}
}  // namespace shape_brace_nofit_false_observe

// --------------------------------------------------------------------------
// A narrowing braced initializer whose source is not constant for another reason (it reads a parameter before the precondition): not a constant, so a narrowing error and nothing about the contract, under every semantic.  Under observe.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_other_observe {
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
use (int k)
{
  char x{nc (R{k}, k)};  // expected-error {{non-constant-expression cannot be narrowed from type}}
  return x;
}
}  // namespace shape_brace_other_observe
