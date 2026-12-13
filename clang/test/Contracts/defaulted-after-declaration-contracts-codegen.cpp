// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce \
// RUN:   -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s --check-prefixes=CHECK,CHECKED
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore \
// RUN:   -triple x86_64-linux-gnu -emit-llvm -o - %s | FileCheck %s --check-prefix=CHECK

// A special member function or comparison operator defaulted after its first
// declaration may have function contract specifiers ([dcl.contract.func]);
// the implicitly defined function evaluates them around its memberwise
// work.  (The union copy operations, which copy the object representation,
// are Runnable/union-defaulted-copy-contract-run.cpp's.)

bool pre_check();
bool post_check();

struct Member {
  Member();
  Member(const Member &);
  Member &operator=(const Member &);
  ~Member();
  bool operator==(const Member &) const;
};

struct S {
  Member M;
  S() pre(pre_check()) post(post_check());
  S(const S &) pre(pre_check()) post(post_check());
  S &operator=(const S &) pre(pre_check()) post(post_check());
  ~S() pre(pre_check()) post(post_check());
  bool operator==(const S &) const pre(pre_check()) post(post_check());
};

// CHECK-LABEL: define {{.*}} @_ZN1SC2Ev(
// CHECKED: call {{.*}} @_Z9pre_checkv()
// CHECK: call void @_ZN6MemberC1Ev(
// CHECKED: call {{.*}} @_Z10post_checkv()
// CHECK: ret void
S::S() = default;

// CHECK-LABEL: define {{.*}} @_ZN1SC2ERKS_(
// CHECKED: call {{.*}} @_Z9pre_checkv()
// CHECK: call void @_ZN6MemberC1ERKS_(
// CHECKED: call {{.*}} @_Z10post_checkv()
// CHECK: ret void
S::S(const S &) = default;

// CHECK-LABEL: define {{.*}} @_ZN1SaSERKS_(
// CHECKED: call {{.*}} @_Z9pre_checkv()
// CHECK: call {{.*}} @_ZN6MemberaSERKS_(
// CHECKED: call {{.*}} @_Z10post_checkv()
// CHECK: ret ptr
S &S::operator=(const S &) = default;

// CHECK-LABEL: define {{.*}} @_ZN1SD2Ev(
// CHECKED: call {{.*}} @_Z9pre_checkv()
// CHECK: call void @_ZN6MemberD1Ev(
// CHECKED: call {{.*}} @_Z10post_checkv()
// CHECK: ret void
S::~S() = default;

// CHECK-LABEL: define {{.*}} @_ZNK1SeqERKS_(
// CHECKED: call {{.*}} @_Z9pre_checkv()
// CHECK: call {{.*}} @_ZNK6MembereqERKS_(
// CHECKED: call {{.*}} @_Z10post_checkv()
// CHECK: ret i1
bool S::operator==(const S &) const = default;
