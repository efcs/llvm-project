// RUN: %clangxx -std=c++26 %s -fcontracts \
// RUN:   -fcontract-evaluation-semantic=observe %libcxx_flags -S -emit-llvm \
// RUN:   -o - | FileCheck %s
// RUN: %clangxx -std=c++26 %s -fcontracts \
// RUN:   -fcontract-evaluation-semantic=enforce %libcxx_flags -S -emit-llvm \
// RUN:   -o - | FileCheck %s
// RUN: %clangxx -std=c++26 %s -fcontracts \
// RUN:   -fcontract-evaluation-semantic=quick_enforce %libcxx_flags -S \
// RUN:   -emit-llvm -o - | FileCheck %s

// The violation arm of an explicit contract check is marked unlikely, as
// [[unlikely]] would mark it, under every semantic that checks
// (observe, enforce and quick_enforce): one branch with likely
// weights per check.




int f_obs(int x) pre(x > 0) post(r : r > 0) {
  contract_assert(x != 3);
  return x;
}

// Three checks.  The success arm is the first successor, so the weights
// favour it.
// CHECK-COUNT-3: br i1 {{.*}}, label %{{.*}}, label %{{.*}}, !prof ![[#]]
// CHECK-NOT: !prof
// CHECK: = !{!"branch_weights", {{.*}}i32 {{[0-9]+}}, i32 1}
// CHECK-NOT: branch_weights

// REQUIRES: contracts-libcxx
