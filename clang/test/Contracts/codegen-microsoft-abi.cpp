// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-pc-windows-msvc -emit-llvm -o /dev/null -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -triple x86_64-pc-windows-msvc -emit-llvm -o /dev/null -verify %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-pc-windows-msvc -emit-llvm -o /dev/null -verify=ctor -DCTOR %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-pc-windows-msvc -emit-llvm -o /dev/null -verify=dtor -DDTOR %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-pc-windows-msvc -fsyntax-only -verify=syntax %s

// Generating code for contract assertions is implemented for the Itanium
// C++ ABI family only: its constructor
// and destructor variants and its caller-destroyed parameters are what the
// evaluation of contract assertions is laid out for.  Under the Microsoft
// ABI, an assertion that reaches code generation is an error, whatever its
// semantic, once per assertion -- under ignore too (the second RUN line),
// although an ignored assertion generates no check: the initial
// implementation's scope is deliberately conservative.  Checking a program
// (-fsyntax-only) and constant evaluation are unaffected.  (An error stops
// the emission of later top-level declarations, so the constructor and
// destructor are checked in runs of their own.)

// syntax-no-diagnostics

#if !defined(CTOR) && !defined(DTOR)
int f(int x) pre(x > 0) post(r : r > 0) { // expected-error 2 {{generating code for contract assertions is not yet implemented for the Microsoft C++ ABI}}
  contract_assert(x != 1); // expected-error {{generating code for contract assertions is not yet implemented for the Microsoft C++ ABI}}
  return x;
}

constexpr int c(int x) pre(x > 0) { return x; }
constexpr int k = c(1);
int use() { return f(1) + k; }
#endif

struct S {
  S() pre(true);
  ~S() post(true);
};
#ifdef CTOR
S::S() {} // ctor-error@-4 {{generating code for contract assertions is not yet implemented for the Microsoft C++ ABI}}
#endif
#ifdef DTOR
S::~S() {} // dtor-error@-6 {{generating code for contract assertions is not yet implemented for the Microsoft C++ ABI}}
#endif
