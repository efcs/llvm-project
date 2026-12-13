// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A lambda in the postcondition of a function with a deduced return type
// may declare and use a local variable of its own.  The postcondition is
// rebuilt once the return type is deduced, and the copy of the lambda gets a
// copy of the local; keeping the original would make it a variable of
// another lambda, which the copy could name only by capturing it.

auto a() post(r : [] { int j = 0; return j == 0; }()) { return 1; }
auto b() post(r : [] {
  int j = 1;
  for (int i = 0; i < 2; ++i)
    j += i;
  return j > 0;
}()) {
  return 1;
}
auto c() post(r : [r] { const int k = r; return k > 0; }()) { return 1; }

int use() { return a() + b() + c(); }

// expected-no-diagnostics
