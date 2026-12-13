// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -S -emit-llvm -o /dev/null -Xclang -verify=obs -Xclang -verify-ignore-unexpected=note
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-contract-violation -o %t.observe
// RUN: %t.observe | FileCheck %s
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=observe -O2 %libcxx_flags -Wno-contract-violation -o %t.observe2
// RUN: %t.observe2 | FileCheck %s
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=ignore %libcxx_flags -S -emit-llvm -o /dev/null -Xclang -verify=ign
// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=ignore %libcxx_flags -o %t.ignore
// RUN: %t.ignore | FileCheck %s

// ../sfinae-contract-report.cpp's candidates, defined and run under the
// observe and ignore semantics: under observe each contract violation is a warning at
// compile time, once, and under both the program prints the candidate that
// ran -- the same one as under every other semantic.  The first RUN line
// checks the compile-time warnings through code generation.
//
// Under ignore nothing is diagnosed at compile time (the ign prefix expects
// no diagnostics).

// ign-no-diagnostics

constexpr int f_brace(int v) pre(v < 5) { return v; }      // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_bound(int v) pre(v < 5) { return v; }      // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_targ(int v) pre(v < 5) { return v; }       // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_dflt_value(int v) pre(v < 5) { return v; } // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_enable_if(int v) pre(v < 5) { return v; }  // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_atomic(int v) pre(v < 5) { return v; }     // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_requires(int v) pre(v < 5) { return v; }   // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_partial(int v) pre(v < 5) { return v; }    // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_not_chosen(int v) pre(v < 5) { return v; } // obs-warning {{contract failed during execution of constexpr function}}
constexpr int f_targ_nofit(int v) pre(v < 5) { return v; } // obs-warning {{contract failed during execution of constexpr function}}

template <int> struct X {};
template <char> struct XC {};
template <bool C, class R> struct ei { using type = R; };
template <class R> struct ei<false, R> {};

template <class T> const char *brace(decltype(T{f_brace(5)}) *) { return "first"; }
template <class T> const char *brace(...) { return "fallback"; }
template <class T> const char *bound(decltype(sizeof(T[f_bound(sizeof(T) + 4)])) *) { return "first"; }
template <class T> const char *bound(...) { return "fallback"; }
template <class T> const char *targ(X<f_targ(sizeof(T) + 4)> *) { return "first"; }
template <class T> const char *targ(...) { return "fallback"; }
template <class T, int = f_dflt_value(sizeof(T) + 4)> const char *dflt_value(int) { return "first"; }
template <class T> const char *dflt_value(...) { return "fallback"; }
template <class T> typename ei<(f_enable_if(sizeof(T) + 4) > 0), const char *>::type enable_if(int) { return "first"; }
template <class T> const char *enable_if(...) { return "fallback"; }
template <class T> requires (f_atomic(sizeof(T) + 4) > 0) const char *atomic(int) { return "first"; }
template <class T> const char *atomic(...) { return "fallback"; }
template <class T> requires requires { T{f_requires(5)}; } const char *req(int) { return "first"; }
template <class T> const char *req(...) { return "fallback"; }
template <class T, class = void> struct partial { static constexpr const char *v = "fallback"; };
template <class T> struct partial<T, decltype(void(T{f_partial(5)}))> { static constexpr const char *v = "first"; };
template <class T> const char *not_chosen(decltype(T{f_not_chosen(5)}) *, long) { return "first"; }
template <class T> const char *not_chosen(T *, int) { return "second"; }
template <class T> const char *targ_nofit(XC<f_targ_nofit(sizeof(T) + 1003)> *) { return "first"; }
template <class T> const char *targ_nofit(...) { return "fallback"; }

int main() {
  __builtin_printf("brace %s\n", brace<char>(nullptr));
  __builtin_printf("bound %s\n", bound<char>(nullptr));
  __builtin_printf("targ %s\n", targ<char>(nullptr));
  __builtin_printf("dflt_value %s\n", dflt_value<char>(0));
  __builtin_printf("enable_if %s\n", enable_if<char>(0));
  __builtin_printf("atomic %s\n", atomic<char>(0));
  __builtin_printf("req %s\n", req<char>(0));
  __builtin_printf("partial %s\n", partial<char>::v);
  __builtin_printf("not_chosen %s\n", not_chosen<char>(nullptr, 0));
  __builtin_printf("targ_nofit %s\n", targ_nofit<char>(nullptr));
}

// CHECK:      brace first
// CHECK-NEXT: bound first
// CHECK-NEXT: targ first
// CHECK-NEXT: dflt_value first
// CHECK-NEXT: enable_if first
// CHECK-NEXT: atomic first
// CHECK-NEXT: req first
// CHECK-NEXT: partial first
// CHECK-NEXT: not_chosen second
// CHECK-NEXT: targ_nofit fallback

// REQUIRES: contracts-libcxx, native
