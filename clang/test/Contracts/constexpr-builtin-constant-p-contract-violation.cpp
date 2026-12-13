// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=enf %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=obs -DOBSERVE %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -fsyntax-only -verify=ign -DIGNORE %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=enf -fexperimental-new-constant-interpreter %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=obs -DOBSERVE -fexperimental-new-constant-interpreter %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -fsyntax-only -verify=ign -DIGNORE -fexperimental-new-constant-interpreter %s

// __builtin_constant_p evaluates its operand speculatively: a contract
// violation met there is not reported, and makes the operand not a constant,
// so the builtin yields false -- under observe as under enforce, for a
// precondition, a contract_assert in the body and a postcondition, in both
// constant evaluators.  Under ignore nothing is checked and the call is a
// constant.  Outside a constant context the violation already makes the fold
// fail.

// enf-no-diagnostics
// ign-no-diagnostics

constexpr int f(int x) pre(x > 0) { return x; } // #f
constexpr int g(int x) { contract_assert(x > 0); return x; }
constexpr int h(int x) post(r : r > 0) { return x; }

// Under ignore nothing is checked, and a failing call is a constant.
#ifdef IGNORE
#define FAILING_IS_CONSTANT true
#else
#define FAILING_IS_CONSTANT false
#endif

// A precondition, a contract_assert in the body, a postcondition.
static_assert(__builtin_constant_p(f(0)) == FAILING_IS_CONSTANT);
static_assert(__builtin_constant_p(g(0)) == FAILING_IS_CONSTANT);
static_assert(__builtin_constant_p(h(0)) == FAILING_IS_CONSTANT);

// Through a constexpr variable.
constexpr bool a = __builtin_constant_p(f(0));
static_assert(a == FAILING_IS_CONSTANT);

// A call that satisfies its contracts is a constant.
static_assert(__builtin_constant_p(f(1)));
static_assert(__builtin_constant_p(g(1)));
static_assert(__builtin_constant_p(h(1)));

// Inside a constexpr function (compiled to bytecode by the interpreter).
constexpr bool inside_pre() { return __builtin_constant_p(f(0)); }
constexpr bool inside_assert() { return __builtin_constant_p(g(0)); }
constexpr bool inside_post() { return __builtin_constant_p(h(0)); }
constexpr bool inside_ok() { return __builtin_constant_p(f(1)); }
static_assert(inside_pre() == FAILING_IS_CONSTANT);
static_assert(inside_assert() == FAILING_IS_CONSTANT);
static_assert(inside_post() == FAILING_IS_CONSTANT);
static_assert(inside_ok());

// Not reported in an initializer that is not required to be constant either.
bool not_constexpr = __builtin_constant_p(f(0));
void local() {
  bool b = __builtin_constant_p(f(0));
  (void)b;
}

#ifdef OBSERVE
// The same assertion already violated outside the speculation, in the same
// evaluation, still makes the operand not a constant; only the violation
// outside it is reported.
// obs-warning@#f 2 {{contract failed during execution of constexpr function}}
constexpr bool twice() {
  f(0);
  return __builtin_constant_p(f(0));
}
static_assert(!twice());

// And a violation earlier in the evaluation, outside the speculation, does not
// make an operand that satisfies its contracts not a constant.
constexpr bool earlier() {
  f(0);
  return __builtin_constant_p(f(1));
}
static_assert(earlier());
#endif
