// RUN: rm -rf %t && mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang -std=c17 -c %t/caller.c -o %t/caller.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags %t/callee.cpp %t/caller.o -o %t/a.out
// RUN: %t/a.out

// A function's own preconditions and postconditions are checked in the
// callee, so a caller that cannot see them -- here a C translation unit
// calling an extern "C" function defined in C++ -- still has them checked,
// and the function keeps its ordinary C symbol and calling convention.

//--- callee.cpp
#include <contracts>

static int violations = 0;
void handle_contract_violation(const std::contracts::contract_violation &) {
  ++violations;
}

extern "C" int positive(const int x) pre(x > 0) post(r : r == x) { return x; }
extern "C" int use_positive(int);

int main() {
  if (use_positive(1) != 1 || violations != 0)
    __builtin_abort();
  if (use_positive(-1) != -1 || violations != 1)
    __builtin_abort();
}

//--- caller.c
int positive(int);
int use_positive(int v) { return positive(v); }
