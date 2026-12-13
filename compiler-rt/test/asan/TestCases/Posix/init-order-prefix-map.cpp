// RUN: %clangxx_asan %s -ffile-prefix-map=%S=/mapped -o %t
// RUN: %env_asan_opts=check_initialization_order=true %run %t

// -ffile-prefix-map remaps the module name of a translation unit's globals
// and the one it passes to __asan_before_dynamic_init alike, so its own
// dynamic initialization is not reported as an initialization-order fiasco.

struct S {
  S() { asm volatile("" : : : "memory"); }
};
static S c;
static int a = 0;
static int b = a;

int main() { return b; }
