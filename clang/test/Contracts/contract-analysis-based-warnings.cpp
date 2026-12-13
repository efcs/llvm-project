// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -Wall -Wthread-safety -Wunreachable-code %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -Wall -Wthread-safety -Wunreachable-code -fcontract-evaluation-semantic=ignore %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -Wall -Wthread-safety -Wunreachable-code -fcontract-evaluation-semantic=observe %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify -Wall -Wthread-safety -Wunreachable-code -fcontract-evaluation-semantic=quick_enforce %s

// The analysis-based warnings, which work on the CFG, see a contract_assert's
// predicate and a postcondition-bearing function's returns as they see any
// other code, whatever the evaluation semantic: a [[noreturn]] call in a
// predicate ends the path (and the assertion after it is unreachable),
// falling off the end of a function with a postcondition is diagnosed, a
// postcondition is not reported unreachable in a function that never
// returns, and -Wuninitialized and -Wthread-safety check a predicate's
// operands.

[[noreturn]] bool fail();
bool check(int);
int noreturn_in_assert(int x) {
  if (x)
    return 1;
  contract_assert(fail()); // expected-warning {{code will never be executed}}
}
int falls_off(int x) {
  contract_assert(check(x));
  if (x)
    return 1;
} // expected-warning {{non-void function does not return a value in all control paths}}
int falls_off_with_post(int x) post(r : r > 0) {
  if (x)
    return 1;
} // expected-warning {{non-void function does not return a value in all control paths}}
int returns_with_post(int x) post(r : r > 0) {
  if (x)
    return 1;
  return 2;
}
int post_never_returns_loop(int x) post(r : r > 0) {
  for (;;) {
  }
}
int post_never_returns_noreturn(int x) post(r : r > 0) {
  fail();
}
int assert_after_return(int x) {
  return x;
  contract_assert(check(x)); // expected-warning {{code will never be executed}}
}
int assert_after_loop(int x) post(r : r > 0) {
  for (;;) {
  }
  contract_assert(check(x)); // expected-warning {{code will never be executed}}
}
int uninit_in_assert() {
  int v; // expected-note {{initialize the variable 'v' to silence this warning}}
  contract_assert(v > 0); // expected-warning {{variable 'v' is uninitialized when used here}}
  return 0;
}
int uninit_in_post() post(r : r > 0) {
  int v; // expected-note {{initialize the variable 'v' to silence this warning}}
  return v; // expected-warning {{variable 'v' is uninitialized when used here}}
}
struct __attribute__((capability("mutex"))) Mutex {
  void lock() __attribute__((acquire_capability()));
  void unlock() __attribute__((release_capability()));
  void assert_held() const __attribute__((assert_capability(this)));
};
Mutex mu;
int guarded __attribute__((guarded_by(mu)));
void reads_guarded_in_assert() {
  contract_assert(guarded > 0); // expected-warning {{reading variable 'guarded' requires holding mutex 'mu'}}
}
void asserts_held_in_assert() {
  contract_assert((mu.assert_held(), true));
  (void)guarded;
}
void locked() {
  mu.lock();
  contract_assert(guarded > 0);
  mu.unlock();
}
