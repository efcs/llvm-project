// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=enforce -emit-llvm -o /dev/null -verify=term -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=enforce -O2 -emit-llvm -o /dev/null -verify=term -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=quick_enforce -emit-llvm -o /dev/null -verify=term -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=quick_enforce -O2 -emit-llvm -o /dev/null -verify=term -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=observe -emit-llvm -o /dev/null -verify=obs -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=observe -O2 -emit-llvm -o /dev/null -verify=obs -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=ignore -emit-llvm -o /dev/null -verify=ign %s
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=ignore -O2 -emit-llvm -o /dev/null -verify=ign %s

// A contract violation in a constant evaluation in the immediate
// context of a substitution of template arguments is reported -- an error
// under a terminating semantic, a warning under observe -- once, and the
// substitution succeeds: a contract never makes the expression non-constant,
// so the semantic never changes which candidate is chosen.  Each
// context has a callee of its own, and -verify pins each report exactly
// once.  The static_asserts pin the chosen candidate under every semantic:
// the first candidate returns a P, the fallback an F.  Most cases only
// declare their templates, so only the substitution evaluates the contract.
// A candidate that substitution keeps but overload resolution does not
// choose is reported too: the evaluation happened.  A signature substituted
// again (another call, explicitly specified then deduced arguments) does not
// report again; one substituted with other arguments does.  The
// noexcept-specifier and if constexpr cases are not immediate contexts and
// report once for each specialization; under a terminating semantic each
// also gives the construct's own error, as outside templates.  The last
// cases are Clang's own: a template argument whose conversion narrows only
// if its value does not fit (judged on the value), and the enable_if
// attribute, whose condition reports its contract violations and keeps its
// value.  Runnable/sfinae-contract-report-run.cpp runs the chosen
// candidates.
//
// The RUN lines cover every semantic at -O0 and -O2: the term prefix for
// enforce and quick_enforce, obs for observe and ign for ignore.

// ign-no-diagnostics

// Each case's callee: its precondition is false for 5.
constexpr int f_brace(int v) pre(v < 5) { return v; }           // #f_brace
constexpr int f_brace_def(int v) pre(v < 5) { return v; }       // #f_brace_def
constexpr int f_bound(int v) pre(v < 5) { return v; }           // #f_bound
constexpr int f_bound_dep(int v) pre(v < 5) { return v; }       // #f_bound_dep
constexpr int f_targ(int v) pre(v < 5) { return v; }            // #f_targ
constexpr int f_dflt_type(int v) pre(v < 5) { return v; }       // #f_dflt_type
constexpr int f_dflt_value(int v) pre(v < 5) { return v; }      // #f_dflt_value
constexpr int f_alias(int v) pre(v < 5) { return v; }           // #f_alias
constexpr int f_enable_if(int v) pre(v < 5) { return v; }       // #f_enable_if
constexpr int f_atomic(int v) pre(v < 5) { return v; }          // #f_atomic
constexpr int f_requires(int v) pre(v < 5) { return v; }        // #f_requires
constexpr int f_concept(int v) pre(v < 5) { return v; }         // #f_concept
constexpr int f_noexcept(int v) pre(v < 5) { return v; }        // #f_noexcept
constexpr int f_partial(int v) pre(v < 5) { return v; }         // #f_partial
constexpr int f_not_chosen(int v) pre(v < 5) { return v; }      // #f_not_chosen
constexpr int f_two_args(int v) pre(v < 5) { return v; }        // #f_two_args
constexpr int f_noexcept_spec(int v) pre(v < 5) { return v; }   // #f_noexcept_spec
constexpr int f_if_constexpr(int v) pre(v < 5) { return v; }    // #f_if_constexpr
constexpr int f_targ_fits(int v) pre(v < 5) { return v; }       // #f_targ_fits
constexpr int f_targ_nofit(int v) pre(v < 5) { return v; }      // #f_targ_nofit
constexpr int f_enable_if_attr(int v) pre(v < 5) { return v; }  // #f_enable_if_attr

// term-error@#f_brace {{contract failed during execution of constexpr function}}
// term-error@#f_brace_def {{contract failed during execution of constexpr function}}
// term-error@#f_bound {{contract failed during execution of constexpr function}}
// term-error@#f_bound_dep {{contract failed during execution of constexpr function}}
// term-error@#f_targ {{contract failed during execution of constexpr function}}
// term-error@#f_dflt_type {{contract failed during execution of constexpr function}}
// term-error@#f_dflt_value {{contract failed during execution of constexpr function}}
// term-error@#f_alias {{contract failed during execution of constexpr function}}
// term-error@#f_enable_if {{contract failed during execution of constexpr function}}
// term-error@#f_atomic {{contract failed during execution of constexpr function}}
// term-error@#f_requires {{contract failed during execution of constexpr function}}
// term-error@#f_concept {{contract failed during execution of constexpr function}}
// term-error@#f_noexcept {{contract failed during execution of constexpr function}}
// term-error@#f_partial {{contract failed during execution of constexpr function}}
// term-error@#f_not_chosen {{contract failed during execution of constexpr function}}
// term-error@#f_two_args 2 {{contract failed during execution of constexpr function}}
// term-error@#f_noexcept_spec 2 {{contract failed during execution of constexpr function}}
// term-error@#f_if_constexpr 2 {{contract failed during execution of constexpr function}}
// term-error@#f_targ_fits {{contract failed during execution of constexpr function}}
// term-error@#f_targ_nofit {{contract failed during execution of constexpr function}}
// term-error@#f_enable_if_attr {{contract failed during execution of constexpr function}}

// obs-warning@#f_brace {{contract failed during execution of constexpr function}}
// obs-warning@#f_brace_def {{contract failed during execution of constexpr function}}
// obs-warning@#f_bound {{contract failed during execution of constexpr function}}
// obs-warning@#f_bound_dep {{contract failed during execution of constexpr function}}
// obs-warning@#f_targ {{contract failed during execution of constexpr function}}
// obs-warning@#f_dflt_type {{contract failed during execution of constexpr function}}
// obs-warning@#f_dflt_value {{contract failed during execution of constexpr function}}
// obs-warning@#f_alias {{contract failed during execution of constexpr function}}
// obs-warning@#f_enable_if {{contract failed during execution of constexpr function}}
// obs-warning@#f_atomic {{contract failed during execution of constexpr function}}
// obs-warning@#f_requires {{contract failed during execution of constexpr function}}
// obs-warning@#f_concept {{contract failed during execution of constexpr function}}
// obs-warning@#f_noexcept {{contract failed during execution of constexpr function}}
// obs-warning@#f_partial {{contract failed during execution of constexpr function}}
// obs-warning@#f_not_chosen {{contract failed during execution of constexpr function}}
// obs-warning@#f_two_args 2 {{contract failed during execution of constexpr function}}
// obs-warning@#f_noexcept_spec 2 {{contract failed during execution of constexpr function}}
// obs-warning@#f_if_constexpr 2 {{contract failed during execution of constexpr function}}
// obs-warning@#f_targ_fits {{contract failed during execution of constexpr function}}
// obs-warning@#f_targ_nofit {{contract failed during execution of constexpr function}}
// obs-warning@#f_enable_if_attr {{contract failed during execution of constexpr function}}

// Which candidate was chosen: the first returns a P, the fallback an F.
struct P { char c[1]; };
struct F { char c[2]; };
template <int> struct X {};
template <char> struct XC {};
template <bool> struct B {};
template <bool C, class R> struct ei { using type = R; };
template <class R> struct ei<false, R> {};
template <bool C, class R> using ei_t = typename ei<C, R>::type;

// A narrowing braced initializer (int to char): declarations only, so only
// the substitution evaluates it.
template <class T> P brace(decltype(T{f_brace(5)}) *);
template <class T> F brace(...);
static_assert(sizeof(brace<char>(nullptr)) == sizeof(P));

// The same with definitions, called from two functions and in an unevaluated
// operand: the signature is substituted more than once, reported once.
template <class T> P brace_def(decltype(T{f_brace_def(5)}) *) { return {}; }
template <class T> F brace_def(...) { return {}; }
int use_brace_def_1() { return sizeof(brace_def<char>(nullptr)); }
int use_brace_def_2() { return sizeof(brace_def<char>(nullptr)); }
static_assert(sizeof(brace_def<char>(nullptr)) == sizeof(P));

// An array bound not dependent on T, evaluated where the template is defined:
// a constant bound, not a VLA.
template <class T> P bound(decltype(sizeof(T[f_bound(5)])) *);
template <class T> F bound(...);
static_assert(sizeof(bound<char>(nullptr)) == sizeof(P));

// An array bound evaluated by the substitution.
template <class T> P bound_dep(decltype(sizeof(T[f_bound_dep(sizeof(T) + 4)])) *);
template <class T> F bound_dep(...);
static_assert(sizeof(bound_dep<char>(nullptr)) == sizeof(P));

// A template argument (a converted constant expression).
template <class T> P targ(X<f_targ(sizeof(T) + 4)> *);
template <class T> F targ(...);
static_assert(sizeof(targ<char>(nullptr)) == sizeof(P));

// Default template arguments, a type and a value.
template <class T, class = decltype(T{f_dflt_type(5)})> P dflt_type(int);
template <class T> F dflt_type(...);
static_assert(sizeof(dflt_type<char>(0)) == sizeof(P));
template <class T, int = f_dflt_value(sizeof(T) + 4)> P dflt_value(int);
template <class T> F dflt_value(...);
static_assert(sizeof(dflt_value<char>(0)) == sizeof(P));

// An alias template.
template <class T> using alias_t = decltype(T{f_alias(5)});
template <class T> P alias(alias_t<T> *);
template <class T> F alias(...);
static_assert(sizeof(alias<char>(nullptr)) == sizeof(P));

// An enable_if-style alias template on a constant condition.
template <class T> ei_t<(f_enable_if(sizeof(T) + 4) > 0), P> enable_if(int);
template <class T> F enable_if(...);
static_assert(sizeof(enable_if<char>(0)) == sizeof(P));

// A requires-clause's atomic constraint, a requires-expression and a concept.
template <class T> requires (f_atomic(sizeof(T) + 4) > 0) P atomic(int);
template <class T> F atomic(...);
static_assert(sizeof(atomic<char>(0)) == sizeof(P));
template <class T> requires requires { T{f_requires(5)}; } P req(int);
template <class T> F req(...);
static_assert(sizeof(req<char>(0)) == sizeof(P));
template <class T> concept narrows_not = requires { T{f_concept(5)}; };
template <narrows_not T> P concept_(int);
template <class T> F concept_(...);
static_assert(sizeof(concept_<char>(0)) == sizeof(P));

// A noexcept operand.
template <class T> P noex(B<noexcept(T{f_noexcept(5)})> *);
template <class T> F noex(...);
static_assert(sizeof(noex<char>(nullptr)) == sizeof(P));

// A class template partial specialization.
template <class T, class = void> struct partial { static constexpr int v = 2; };
template <class T> struct partial<T, decltype(void(T{f_partial(5)}))> { static constexpr int v = 1; };
static_assert(partial<char>::v == 1);

// A candidate that substitution keeps but overload resolution does not
// choose (the second is the better match for 0): still reported, once.
template <class T> P not_chosen(decltype(T{f_not_chosen(5)}) *, long);
template <class T> F not_chosen(T *, int);
static_assert(sizeof(not_chosen<char>(nullptr, 0)) == sizeof(F));

// Two substitutions with different arguments are two contract violations.
template <class T> P two_args(decltype(T{f_two_args(5)}) *);
template <class T> F two_args(...);
static_assert(sizeof(two_args<char>(nullptr)) == sizeof(P));
static_assert(sizeof(two_args<signed char>(nullptr)) == sizeof(P));

// Not immediate contexts: a noexcept-specifier and if constexpr, each
// evaluated once for each specialization (two here).
template <class T> int noexcept_spec() noexcept(f_noexcept_spec(sizeof(T) + 4) > 0) { return 1; } // #noexcept_spec
// term-error@#noexcept_spec 2 {{noexcept specifier argument is not a constant expression}}
bool noexcept_spec_1 = noexcept(noexcept_spec<char>());
bool noexcept_spec_2 = noexcept(noexcept_spec<char>());
bool noexcept_spec_3 = noexcept(noexcept_spec<signed char>());
template <class T> int if_constexpr() { if constexpr (f_if_constexpr(sizeof(T) + 4) > 0) return 1; else return 2; } // #if_constexpr
// term-error@#if_constexpr 2 {{constexpr if condition is not a constant expression}}
int use_if_constexpr() { return if_constexpr<char>() + if_constexpr<char>(); }
int use_if_constexpr_2() { return if_constexpr<signed char>(); }

// A template argument converted to char: narrowing only if the value does
// not fit.  The contract does not make the source non-constant, so it is
// judged on its value under every semantic: 9 fits, 1004 does not
// (a substitution failure under ignore too).
template <class T> P targ_fits(XC<f_targ_fits(sizeof(T) + 4)> *);
template <class T> F targ_fits(...);
static_assert(sizeof(targ_fits<char>(nullptr)) == sizeof(P));
template <class T> P targ_nofit(XC<f_targ_nofit(sizeof(T) + 1003)> *);
template <class T> F targ_nofit(...);
static_assert(sizeof(targ_nofit<char>(nullptr)) == sizeof(F));

// The enable_if attribute decides overload resolution: the contract does not,
// but its violation is reported.
constexpr int enable_if_attr(int x) __attribute__((enable_if(f_enable_if_attr(x) > 0, ""))) { return 1; }
constexpr int enable_if_attr(long) { return 2; }
static_assert(enable_if_attr(5) == 1);
