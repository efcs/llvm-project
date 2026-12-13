// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -O2 -verify-ignore-unexpected=note -emit-llvm -o /dev/null -verify %s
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
// Two preconditions: the first true, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_T_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_T_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_T_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_T_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_F_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_F_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second true; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_NR_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second false; the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_CD_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_CD_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_F_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_CD_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_CD_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NC_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_NC_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NR_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_NR_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second not constant when the argument is unknown (reads it); the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NC_NR_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v > 0)
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_NC_NR_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body is constant.  Called with the constant 1, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pp_NC_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pp_NC_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_T_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_T_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_T_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_T_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_F_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_F_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second true; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_NR_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second false; the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_CD_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_CD_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_F_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_CD_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_CD_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NC_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_NC_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NR_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_NR_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second not constant when the argument is unknown (reads it); the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NC_NR_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v > 0)
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_NC_NR_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body is constant.  Called with the constant 1, in a namespace-scope variable (constant or dynamic initialization), under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_nonconst_pp_NC_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_nonconst_pp_NC_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_T_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_T_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_T_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_T_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_F_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_F_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_F_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_F_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second true; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NR_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_NR_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second false; the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_CD_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_CD_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_F_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_F_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_CD_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_CD_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NC_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_NC_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NR_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_NR_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second not constant when the argument is unknown (reads it); the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NC_NR_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v > 0)
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_NC_NR_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body is constant.  Called with the constant 1, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pp_NC_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (1);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pp_NC_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second false; the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_T_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_T_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_T_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_T_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second true; the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_F_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_F_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second true; the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (true)
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_NR_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (p)];
  return sizeof a;
}
}  // namespace vla_pp_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second false; the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_CD_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_CD_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_F_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_CD_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_CD_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NC_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v == 1 || rt ())
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_NC_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_NR_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second not constant when the argument is unknown (reads it); the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NC_NR_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v > 0)
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_NC_NR_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body is constant.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NC_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char a[f (1)];
  return sizeof a;
}
}  // namespace vla_pp_NC_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_NC_u_reads_quick_enforce {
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
}  // namespace vla_pp_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_F_u_reads_quick_enforce {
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
}  // namespace vla_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NR_NC_u_reads_quick_enforce {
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
}  // namespace vla_pp_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_T_T_u_reads_quick_enforce {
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
}  // namespace vla_pp_T_T_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_NC_k_rt_quick_enforce {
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
}  // namespace vla_pp_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_NC_F_k_rt_quick_enforce {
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
}  // namespace vla_pp_NC_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in an array bound, where VLAs are available, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so nothing about the contracts is reported, and the value is initialized at run time.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace vla_pp_F_F_k_rt_quick_enforce {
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
}  // namespace vla_pp_F_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_T_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_T_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_T_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (true)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_T_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second true; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace narrow_pp_F_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_F_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second true; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_T_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace narrow_pp_NR_T_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (p)};
  return k;
}
}  // namespace narrow_pp_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second false; the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_CD_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (1)};
  return k;
}
}  // namespace narrow_pp_CD_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace narrow_pp_F_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first constant (true) for the known argument, not constant otherwise, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_CD_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v == 1 || rt ())
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (1)};
  return k;
}
}  // namespace narrow_pp_CD_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second constant (true) for the known argument, not constant otherwise; the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NC_CD_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace narrow_pp_NC_CD_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the second is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (1)};
  return k;
}
}  // namespace narrow_pp_NR_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second not constant when the argument is unknown (reads it); the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first is reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NC_NR_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (v > 0)
{
  return 1;
}

int
use (int p)
{
  char k{f (1)};
  return k;
}
}  // namespace narrow_pp_NC_NR_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (1)};
  return k;
}
}  // namespace narrow_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body is constant.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NC_F_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  char k{f (1)};
  return k;
}
}  // namespace narrow_pp_NC_F_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_NC_u_reads_quick_enforce {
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
}  // namespace narrow_pp_F_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_F_u_reads_quick_enforce {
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
}  // namespace narrow_pp_NR_F_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NR_NC_u_reads_quick_enforce {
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
}  // namespace narrow_pp_NR_NC_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first true, the second true; the body reads the argument.  Called with an object whose value is not known at compile time, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_T_T_u_reads_quick_enforce {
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
}  // namespace narrow_pp_T_T_u_reads_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_NC_k_rt_quick_enforce {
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
}  // namespace narrow_pp_F_NC_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first never constant (calls a non-constexpr function), the second false; the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_NC_F_k_rt_quick_enforce {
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
}  // namespace narrow_pp_NC_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second false; the body calls a non-constexpr function.  Called with the constant 1, in a braced initializer of a char local, which narrows unless its source is a constant, under quick_enforce.
// The evaluation outside the predicates does not complete as a constant, so the source is not a constant and the conversion narrows: a narrowing error, and nothing about the contracts.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_pp_F_F_k_rt_quick_enforce {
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
}  // namespace narrow_pp_F_F_k_rt_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  int x = 1;
  contract_assert (rt ());  // expected-error {{contract failed during execution of constexpr function}}
  return x;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pa_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  int x = 1;
  contract_assert (false);  // expected-error {{contract failed during execution of constexpr function}}
  return x;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pa_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pa_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  int x = 1;
  contract_assert (rt ());  // expected-error {{contract failed during execution of constexpr function}}
  return x;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pa_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  post (r: rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pq_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  post (r: false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pq_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_pq_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  post (r: rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_pq_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_F_NC_u_const_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_nest_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_NR_F_u_const_quick_enforce {
constexpr int
inner (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_nest_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a const local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace const_local_nest_NR_NC_u_const_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  return inner (v);
}

int
use (int p)
{
  const int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace const_local_nest_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pa_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  int x = 1;
  contract_assert (rt ());  // expected-error {{contract failed during execution of constexpr function}}
  return x;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pa_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pa_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  int x = 1;
  contract_assert (false);  // expected-error {{contract failed during execution of constexpr function}}
  return x;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pa_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition, then contract_assert after the body computes its value: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pa_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  int x = 1;
  contract_assert (rt ());  // expected-error {{contract failed during execution of constexpr function}}
  return x;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pa_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pq_F_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  post (r: rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pq_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pq_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  post (r: false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pq_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition and a postcondition: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_pq_NR_NC_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  post (r: rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_pq_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_nest_F_NC_u_const_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return inner (v);
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_nest_F_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_nest_NR_F_u_const_quick_enforce {
constexpr int
inner (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  return inner (v);
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_nest_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// A precondition on the called function and one on the function it calls: the first not constant when the argument is unknown (reads it), the second never constant (calls a non-constexpr function); the body is constant.  Called with an object whose value is not known at compile time, in a constexpr variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constexpr_var_nest_NR_NC_u_const_quick_enforce {
constexpr int
inner (const int &v)
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
{
  return inner (v);
}

int g = 1;
constexpr int k = f (g);  // expected-error {{must be initialized by a constant expression}}
}  // namespace constexpr_var_nest_NR_NC_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a static local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace static_local_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  static int k = f (p);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace static_local_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a static local, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace static_local_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int
use (int p)
{
  static int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
  return k;
}
}  // namespace static_local_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a namespace-scope const variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_const_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
const int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_const_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a namespace-scope const variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace ns_const_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
const int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace ns_const_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a thread_local variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace thread_local_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
thread_local int k = f (g);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace thread_local_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a thread_local variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace thread_local_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
thread_local int k = f (1);  // expected-error {{initialization of constant-initialized variable failed}}
}  // namespace thread_local_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a constinit variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constinit_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constinit int k = f (g);  // expected-error {{variable does not have a constant initializer}}
}  // namespace constinit_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a constinit variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace constinit_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constinit int k = f (1);  // expected-error {{variable does not have a constant initializer}}
}  // namespace constinit_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a static_assert, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace static_assert_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
static_assert (f (g) == 1);  // expected-error {{static assertion expression is not an integral constant expression}}
}  // namespace static_assert_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a static_assert, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace static_assert_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
static_assert (f (1) == 1);  // expected-error {{static assertion expression is not an integral constant expression}}
}  // namespace static_assert_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a template argument, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace targ_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
template <int> struct X {};
X<f (g)> x;  // expected-error {{non-type template argument is not a constant expression}}
}  // namespace targ_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a template argument, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace targ_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
template <int> struct X {};
X<f (1)> x;  // expected-error {{non-type template argument is not a constant expression}}
}  // namespace targ_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in an enumerator's value, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace enumerator_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
enum E { e = f (g) };  // expected-error {{expression is not an integral constant expression}}
}  // namespace enumerator_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in an enumerator's value, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace enumerator_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
enum E { e = f (1) };  // expected-error {{expression is not an integral constant expression}}
}  // namespace enumerator_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a case label, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace case_label_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int
use (int s)
{
  switch (s)
    {
    case f (g):  // expected-error {{case value is not a constant expression}}
      return 1;
    }
  return 0;
}
}  // namespace case_label_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a case label, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace case_label_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int
use (int s)
{
  switch (s)
    {
    case f (1):  // expected-error {{case value is not a constant expression}}
      return 1;
    }
  return 0;
}
}  // namespace case_label_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in an if constexpr condition, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace if_constexpr_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int
use ()
{
  if constexpr (f (g) == 1)  // expected-error {{constexpr if condition is not a constant expression}}
    return 1;
  return 0;
}
}  // namespace if_constexpr_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in an if constexpr condition, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace if_constexpr_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
int
use ()
{
  if constexpr (f (1) == 1)  // expected-error {{constexpr if condition is not a constant expression}}
    return 1;
  return 0;
}
}  // namespace if_constexpr_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first not constant when the argument is unknown (reads it), the second false; the body is constant.  Called with an object whose value is not known at compile time, in a braced initializer of a constexpr char variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_constexpr_pp_NR_F_u_const_quick_enforce {
constexpr int
f (const int &v)
  pre (v > 0)  // expected-error {{contract failed during execution of constexpr function}}
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr char k{f (g)};  // expected-error {{must be initialized by a constant expression}}
}  // namespace narrow_constexpr_pp_NR_F_u_const_quick_enforce

// --------------------------------------------------------------------------
// Two preconditions: the first false, the second never constant (calls a non-constexpr function); the body is constant.  Called with the constant 1, in a braced initializer of a constexpr char variable, under quick_enforce.
// The evaluation completes, so the first and the second are each reported, as an error.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace narrow_constexpr_pp_F_NC_k_const_quick_enforce {
constexpr int
f (const int &v)
  pre (false)  // expected-error {{contract failed during execution of constexpr function}}
  pre (rt ())  // expected-error {{contract failed during execution of constexpr function}}
{
  return 1;
}

int g = 1;
constexpr char k{f (1)};  // expected-error {{must be initialized by a constant expression}}
}  // namespace narrow_constexpr_pp_F_NC_k_const_quick_enforce

// --------------------------------------------------------------------------
// A constexpr aggregate whose initializer calls a function with a false precondition, then a returned read of its member: reported once, at the initializer's evaluation; the read adds nothing.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_agg_member_read_quick_enforce {
constexpr int
f (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

struct S
{
  int a, b;
};

constexpr S v7{f (0), 1};  // expected-error {{must be initialized by a constant expression}}

int
g ()
{
  return v7.a;
}
}  // namespace shape_agg_member_read_quick_enforce

// --------------------------------------------------------------------------
// A narrowing braced initializer (int to char) whose source completes apart from its not-constant precondition: a constant whose value fits, and the contract reported once, as the array bound beside it.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_brace_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  char x{nc (r, 1)};
  return x;
}
}  // namespace shape_m9_brace_nc_quick_enforce

// --------------------------------------------------------------------------
// The same call as an array bound: a constant bound, and the contract reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_bound_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  char a[nc (r, 1)];
  return sizeof a;
}
}  // namespace shape_m9_bound_nc_quick_enforce

// --------------------------------------------------------------------------
// A narrowing braced initializer from a call whose precondition is false: a constant whose value fits, the contract reported once, as the array bound beside it.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_brace_false_quick_enforce {
constexpr int
fl (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

int
use ()
{
  char x{fl (1)};
  return x;
}
}  // namespace shape_m9_brace_false_quick_enforce

// --------------------------------------------------------------------------
// The same call as an array bound: a constant bound, the contract reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_m9_bound_false_quick_enforce {
constexpr int
fl (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

int
use ()
{
  char a[fl (1)];
  return sizeof a;
}
}  // namespace shape_m9_bound_false_quick_enforce

// --------------------------------------------------------------------------
// An int to float braced initializer from a call that completes apart from its not-constant precondition: a constant that fits, the contract reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_float_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  float x{nc (r, 1)};
  return x;
}
}  // namespace shape_brace_float_nc_quick_enforce

// --------------------------------------------------------------------------
// A narrowing braced initializer whose source completes apart from its not-constant precondition with a value that does not fit: the contract reported once and a narrowing error, under every semantic.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_nofit_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  char x{nc (r, 1000)};  // expected-error {{constant expression evaluates to 1000 which cannot be narrowed to type}}
  return x;
}
}  // namespace shape_brace_nofit_nc_quick_enforce

// --------------------------------------------------------------------------
// A narrowing braced initializer from a call whose precondition is false and whose value does not fit: the contract reported once and a narrowing error, under every semantic.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_nofit_false_quick_enforce {
constexpr int
fg (int v)
  pre (v < 5)  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

int
use ()
{
  char x{fg (1000)};  // expected-error {{constant expression evaluates to 1000 which cannot be narrowed to type}}
  return x;
}
}  // namespace shape_brace_nofit_false_quick_enforce

// --------------------------------------------------------------------------
// A returned braced list converted to char from a call that completes apart from its not-constant precondition: reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_return_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

char
use (const R &r)
{
  return {nc (r, 1)};  // expected-warning {{braces around scalar initializer}}
}
}  // namespace shape_brace_return_nc_quick_enforce

// --------------------------------------------------------------------------
// A functional cast char{...} of such a call: reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_cast_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  char x = char{nc (r, 1)};
  return x;
}
}  // namespace shape_brace_cast_nc_quick_enforce

// --------------------------------------------------------------------------
// An aggregate's char member braced-initialized from such a call: reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_agg_char_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace shape_brace_agg_char_nc_quick_enforce

// --------------------------------------------------------------------------
// An initializer_list<char> from such a call: the element's narrowing check reports once; the backing array's initialization adds nothing.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_il_char_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  std::initializer_list<char> l{nc (r, 1)};
  return *l.begin ();
}
}  // namespace shape_brace_il_char_nc_quick_enforce

// --------------------------------------------------------------------------
// A narrowing braced initializer whose source is not constant for another reason (it reads a parameter before the precondition): not a constant, so a narrowing error and nothing about the contract, under every semantic.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_other_quick_enforce {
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
}  // namespace shape_brace_other_quick_enforce

// --------------------------------------------------------------------------
// A constexpr char variable braced-initialized from a call whose precondition is false: reported once (the narrowing check and the variable's own evaluation are not two reports).  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_constexpr_false_quick_enforce {
constexpr int
fl (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

int
use ()
{
  constexpr char x{fl (1)};  // expected-error {{must be initialized by a constant expression}}
  return x;
}
}  // namespace shape_brace_constexpr_false_quick_enforce

// --------------------------------------------------------------------------
// A template argument char{...} of a call whose precondition is false: reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_targ_false_quick_enforce {
constexpr int
fl (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

template <char>
struct X
{
};

X<char{fl (1)}> x;  // expected-error {{non-type template argument is not a constant expression}}
}  // namespace shape_brace_targ_false_quick_enforce

// --------------------------------------------------------------------------
// A const char local braced-initialized from a call that completes apart from its not-constant precondition: notionally constant, reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_const_local_nc_quick_enforce {
struct R
{
  int n;
};

constexpr int
nc (const R &r, int o)
  pre (o < r.n)  // expected-error {{contract failed during execution of constexpr function}}
{
  return o;
}

int
use (const R &r)
{
  const char x{nc (r, 1)};  // expected-error {{initialization of constant-initialized variable failed}}
  return x;
}
}  // namespace shape_brace_const_local_nc_quick_enforce

// --------------------------------------------------------------------------
// A static char local braced-initialized from a call whose precondition is false: reported once.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_brace_static_local_false_quick_enforce {
constexpr int
fl (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

int
use ()
{
  static char x{fl (1)};  // expected-error {{initialization of constant-initialized variable failed}}
  return x;
}
}  // namespace shape_brace_static_local_false_quick_enforce

// --------------------------------------------------------------------------
// A char member's default member initializer calls a function whose precondition is false, and two constexpr variables use it: the definition's narrowing check and each use are separate constructs, so three reports at the one assertion.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_nsdmi_quick_enforce {
constexpr int
fl (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}  // expected-error {{contract failed during execution of constexpr function}}  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

struct N
{
  char c{fl (1)};
};

constexpr N n1{};  // expected-error {{must be initialized by a constant expression}}
constexpr N n2{};  // expected-error {{must be initialized by a constant expression}}
}  // namespace shape_nsdmi_quick_enforce

// --------------------------------------------------------------------------
// A char parameter's default argument is a braced call whose precondition is false, and two constexpr variables call the function with it: the definition's narrowing check and each use, three reports at the one assertion.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace shape_default_arg_quick_enforce {
constexpr int
fl (int v)
  pre (v > 5)  // expected-error {{contract failed during execution of constexpr function}}  // expected-error {{contract failed during execution of constexpr function}}  // expected-error {{contract failed during execution of constexpr function}}
{
  return v;
}

constexpr int
d (char c = {fl (1)})  // expected-warning {{braces around scalar initializer}}
{
  return c;
}

constexpr int u1 = d ();  // expected-error {{must be initialized by a constant expression}}
constexpr int u2 = d ();  // expected-error {{must be initialized by a constant expression}}
}  // namespace shape_default_arg_quick_enforce

// --------------------------------------------------------------------------
// A narrowing braced initializer T{fs (5)} in a return-type SFINAE context, fs's precondition false for 5: reported once, and the substitution succeeds.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace sfinae_brace_quick_enforce {
constexpr int
fs (int v)
  pre (v < 5)  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace sfinae_brace_quick_enforce

// --------------------------------------------------------------------------
// An array bound T[fs (5)] in the same SFINAE position: reported once, a constant bound, and the substitution succeeds.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace sfinae_bound_quick_enforce {
constexpr int
fs (int v)
  pre (v < 5)  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace sfinae_bound_quick_enforce

// --------------------------------------------------------------------------
// A template argument fs (sizeof (T) + 4) converted to char, a value that fits, in the same SFINAE position: the conversion's narrowing check and the argument's evaluation are one report, however often the substitution converts it, and the substitution succeeds.  Under quick_enforce.
// Compiled through code generation.
// --------------------------------------------------------------------------
namespace sfinae_targ_char_quick_enforce {
constexpr int
fs (int v)
  pre (v < 5)  // expected-error {{contract failed during execution of constexpr function}}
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
}  // namespace sfinae_targ_char_quick_enforce
