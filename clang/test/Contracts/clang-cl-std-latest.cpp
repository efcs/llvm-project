// RUN: %clang_cl --target=x86_64-pc-windows-msvc /std:c++latest /Zs -Xclang -verify -- %s
// expected-no-diagnostics

// clang-cl /std:c++latest selects the newest standard and enables contracts,
// so a precondition parses.
//
// /Zs stops after semantic analysis, so no code is generated, and
// -verify requires that no diagnostic is issued.

int f(int x) pre(x > 0) { return x; }
