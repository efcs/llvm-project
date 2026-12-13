// RUN: %clang_cc1 -std=c++98 -fsyntax-only -verify=cxx98-off %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p4451 -fsyntax-only -verify=cxx26 %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p4451 -emit-pch -o %t.pch -DTEST_PCH %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p4451 -include-pch %t.pch -fsyntax-only -verify=pch-use -DTEST_PCH_USE %s
// RUN: %clang -std=c++26 -fcontracts-p4451 -fno-contracts -Werror=unused-command-line-argument -fsyntax-only -DTEST_DISABLED %s

#if defined(TEST_DISABLED)
#if defined(__cpp_contracts) || defined(__clang_contracts_p4451)
#error "contracts macros must not be defined when -fno-contracts is passed"
#endif
int disabled_ok() { return 0; }

#elif defined(TEST_PCH_USE)
// pch-use-no-diagnostics
int use_pch() { return pch_fn(1); }

#elif defined(TEST_PCH)
// Function template with deduced auto return type and postcondition result name
// must serialize cleanly into a PCH.
template <class T> auto pch_fn(T x) post(r : r > 0);
template <class T> auto pch_fn(T x) { return x; }

#elif __cplusplus < 201103L
// C++98 without -fcontracts: __contract_assert must diagnose cleanly, not crash.
void cxx98_test() {
  __contract_assert(true); // cxx98-off-error {{'__contract_assert' requires '-fcontracts'}}
}

#else
// Trailing-return pointer-to-member declarators naming `pre` or `post`.
struct pre { int x; };
template <class T> struct post { T y; };
auto ptm1() -> int pre::*;
auto ptm2() -> void (pre::*)();
auto ptm3() -> int post<int>::*;
auto ptm4() -> int pre::* pre(true);

// Compound deduced return types with postcondition result names.
const auto &deduced_ref_bad(int &x) post(r : r > 0); // cxx26-error {{result name 'r' cannot appear in a postcondition for a function declaration with a deduced return type unless it is a definition}}
                                                      // cxx26-note@-1 {{return type declared here}}
const auto &deduced_ref_ok(int &x) post(r : r > 0) { return x; }
auto *deduced_ptr_ok(int &x) post(r : r != nullptr) { return &x; }

// Redeclaration differing only in top-level const on a parameter.
void redecl_cv(int x) pre(x > 0);
void redecl_cv(const int x) pre(x > 0) {}

// Result-name [[maybe_unused]] must go through ProcessDeclAttributeList.
int bad_attr(int x) post(r [[maybe_unused(1, 2)]] : r > 0) { return x; } // cxx26-error {{attribute 'maybe_unused' cannot have an argument list}}

// Invalid P4451 specifier must mark assertion invalid and not cascade into
// redeclaration mismatch diagnostics.
void bad_p4451(int x) pre<bogus_label>(x > 0); // cxx26-error {{assertion-control-specifier must name 'std::contracts::controls::enforced'; name lookup finds nothing}}
                                                // cxx26-note@-1 {{no declaration of 'std::contracts::controls::enforced' precedes it; '<contracts>' declares it}}
void bad_p4451(int x) pre(x > 0) {}

// Explicit specialization of a member of a nested class inside a class template
// must not inherit primary template contracts ([temp.expl.spec]p12).
template <class T>
struct Outer {
  struct Inner {
    constexpr int f(int x) pre(false) { return x; }
  };
};
template <>
constexpr int Outer<int>::Inner::f(int x) { return x + 1; }
static_assert(Outer<int>::Inner{}.f(41) == 42);

// Dependent template with auto return and invalid contract must not assert in
// ActOnContractsOnFinishFunctionBody.
template <class T>
auto dep_auto_bad(T x) pre(undeclared_xyz) post(r : r > 0) { // cxx26-error {{use of undeclared identifier 'undeclared_xyz'}}
  return x;
}
#endif
