// RUN: %clangxx -std=c++26 %s -fcontracts \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -fsyntax-only \
// RUN:   2>&1 | FileCheck %s

// Constant-evaluation observe-violation reporting volume.  Clang applies no
// cap to the observe violations it reports for one evaluation, and so never
// summarises the rest with a note like "and N more contract violation not
// shown"; it reports every violation.  This test pins that behaviour: all
// nine are reported, and there is no summary line, so a cap added later
// would have to update this test.

#include <contracts>

// Nine const-but-false observe violations in one evaluation: Clang reports all
// nine and emits no cap-summary note.
// CHECK-COUNT-9: contract failed during execution of constexpr function
// CHECK-NOT: not shown
constexpr int f(int x) {
  contract_assert(x > 0);
  contract_assert(x > 1);
  contract_assert(x > 2);
  contract_assert(x > 3);
  contract_assert(x > 4);
  contract_assert(x > 5);
  contract_assert(x > 6);
  contract_assert(x > 7);
  contract_assert(x > 8);
  return x;
}

constexpr int bad = f(-1);

// REQUIRES: contracts-libcxx
