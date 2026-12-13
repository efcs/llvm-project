// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=expected,observe -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=expected,enforce -verify-ignore-unexpected=note %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -fsyntax-only -verify=expected,observe -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=expected,enforce -verify-ignore-unexpected=note -fexperimental-new-constant-interpreter %s

// A function is made immediate by an immediate invocation in it that is not
// a constant expression; a contract violation does not make an expression
// non-constant, so it never makes the enclosing function
// immediate.  Under enforce the violation is
// diagnosed as an error where the consteval call is, and not_escalating<int>
// stays an ordinary constexpr function whose address may be taken; under
// observe it is a warning.  Both constant evaluators.



consteval int cv(int x) pre(x > 0) { return x; } // observe-warning 1+ {{contract failed}} enforce-error 1+ {{contract failed}}
template <class T> constexpr int not_escalating(T) { return cv(0); } // enforce-error 1+ {{call to consteval function 'cv' is not a constant expression}}
int (*pointer)(int) = &not_escalating<int>;
