// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -Wno-TU-local-entity-exposure %t/M.cppm -emit-module-interface -o %t/M.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   %t/M.pcm -emit-llvm -o - | FileCheck %t/M.cppm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -fmodule-file=M=%t/M.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -Wno-TU-local-entity-exposure %t/M.cppm -emit-reduced-module-interface -o %t/M.reduced.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-linux-gnu \
// RUN:   -fmodule-file=M=%t/M.reduced.pcm %t/Use.cpp -emit-llvm -o - | FileCheck %t/Use.cpp

// Lambda-expressions in the contracts of a module interface's functions --
// copy and reference captures, a result-name capture, a contract_assert, a
// function template, a nested and a generic lambda -- in a two-phase build:
// the module file is itself compiled to code, and an importer of a full or
// a reduced interface emits the inline functions it uses with their checks.
// The predicates name the closure types' call operators before the closure
// types' own declarations are read back.

//--- M.cppm
export module M;
export inline int pre_lambda(const int x) pre([&] { return x > 0; }()) {
  return x;
}
export inline int post_lambda(const int x) post(r : [r] { return r > 0; }()) {
  return x;
}
export inline int assert_lambda(const int x) {
  contract_assert([=] { return x > 0; }());
  return x;
}
export template <class T> T tmpl_lambda(const T v) post(r : [&] { return r == v; }()) {
  return v;
}
export int non_inline(const int x) pre([&] { return x > 0; }()) { return x; }
export inline int nested(const int x)
    pre([&] { return [&] { return x > 0; }(); }()) {
  return x;
}
export inline int generic(const int x) pre([](auto v) { return v > 0; }(x)) {
  return x;
}
export int use_all(int v) {
  return pre_lambda(v) + post_lambda(v) + assert_lambda(v) + tmpl_lambda(v) +
         non_inline(v) + nested(v) + generic(v);
}

// CHECK-LABEL: define {{.*}} @_ZW1M10non_inlinei(
// CHECK: call {{.*}} @_ZZW1M10non_inlineiEc_NKUlvE_clEv(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M7use_alli(
// CHECK-LABEL: define {{.*}} @_ZW1M10pre_lambdai(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M11post_lambdai(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M13assert_lambdai(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M11tmpl_lambdaIiET_S1_(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M6nestedi(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M7generici(
// CHECK: call void @llvm.trap()

//--- Use.cpp
import M;
int use(int v) {
  return pre_lambda(v) + post_lambda(v) + assert_lambda(v) + tmpl_lambda(v) +
         non_inline(v) + nested(v) + generic(v) + use_all(v);
}
// CHECK-LABEL: define {{.*}} @_ZW1M10pre_lambdai(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M11post_lambdai(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M13assert_lambdai(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M11tmpl_lambdaIiET_S1_(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M6nestedi(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define {{.*}} @_ZW1M7generici(
// CHECK: call void @llvm.trap()
