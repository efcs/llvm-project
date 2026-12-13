// DEFINE: %{cc} = %clangxx -std=c++26 %libcxx_flags -fsyntax-only -Xclang -verify %s
//
// RUN: %{cc} -fcontracts-p4451
// RUN: %{cc} -fcontracts -fcontracts-p4451
// REQUIRES: contracts-libcxx

// expected-no-diagnostics

// P4451: feature-test macros.  Under -fcontracts-p4451, and under
// -fcontracts-p3400 and -fcontracts-p3850, which imply it,
// __cpp_contracts and __cpp_lib_contracts are raised from P2900's 202502L
// (to P4451R2's 202611L, not pinned) and __clang_contracts_p4451 is
// defined; the P3400 library is there only with P3400.  (A later
// -fno-contracts-p4451: p4451-diag-no-flag.cpp.)
//
// Each RUN line is one flag combination; -DP3400 marks those that
// provide the P3400 library.

#include <contracts>  // `enforced`

#if !(__cpp_contracts > 202502L)
#error "__cpp_contracts"
#endif
#if !(__cpp_lib_contracts > 202502L)
#error "__cpp_lib_contracts"
#endif
#if !(__clang_contracts_p4451 > 0)
#error "__clang_contracts_p4451"
#endif
#ifdef P3097
// P3850 implies P3097 too, whose value, 202612L, is above P4451's, which
// __cpp_lib_contracts carries; __cpp_contracts is the greater of the two.
#if !(__cpp_contracts >= __cpp_lib_contracts)
#error "__cpp_contracts below P4451's value"
#endif
#if __cpp_contracts != 202612L
#error "__cpp_contracts not P3097's value"
#endif
#else
// Without P3097, nothing else raises __cpp_contracts: both macros carry
// P4451's value.
#if __cpp_contracts != __cpp_lib_contracts
#error "__cpp_contracts and __cpp_lib_contracts differ"
#endif
#endif
#if defined(P3400) != defined(__cpp_lib_contracts_labels)
#error "__cpp_lib_contracts_labels"
#endif

constexpr auto &t = std::contracts::controls::enforced;
