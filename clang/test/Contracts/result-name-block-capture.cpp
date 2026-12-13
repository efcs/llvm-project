// RUN: %clang_cc1 -std=c++26 -fcontracts -fblocks -fsyntax-only -verify %s

// A block in a postcondition cannot capture the result name: unlike a
// lambda's capture, which copies or refers to the returned object, a block
// holds a variable, and a result name has none.
// A lambda may, and a block naming something else is fine.

int b1() post(r : ^{ return r > 0; }()) { return 1; } // expected-error {{result name 'r' cannot be captured by a block}} \
                                                      // expected-note {{'r' declared here}}
int b2(const int x) post(r : ^{ return x > 0; }()) { return x; }
int b3() post(r : [r] { return r > 0; }()) { return 1; }
