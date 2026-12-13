// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/API.cppm -emit-module-interface -o %t/API.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/Use.cppm -fmodule-file=API=%t/API.pcm -fsyntax-only -verify
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/Use.cppm -fmodule-file=API=%t/API.pcm -fcontract-evaluation-semantic=quick_enforce -triple x86_64-unknown-linux-gnu -emit-llvm -o - | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/API.cppm -emit-reduced-module-interface -o %t/API-reduced.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/Use.cppm -fmodule-file=API=%t/API-reduced.pcm -fsyntax-only -verify

// An importer instantiates, from inside nested generic lambdas, an imported
// member template whose preconditions call another member, a static member
// template whose postcondition names the result, and a class template
// constructor whose postcondition calls a member declared after it.

//--- API.cppm
export module API;

export struct Result {
  int size() const { return 1; }
  template <class Index>
  int operator[](Index index) const pre(index >= 0) pre(index < size()) {
    return index;
  }
  template <class F>
  static Result build(F &&fill) post(result : result.size() == 1) {
    fill();
    return {};
  }
};

export template <class T> struct LateMemberTemplateContract {
  LateMemberTemplateContract() post(this->size() == 0) {}
  int size() const { return 0; }
};

//--- Use.cppm
// expected-no-diagnostics
export module Use;
import API;

LateMemberTemplateContract<int> late_member_template_contract;

template <bool Value, class F> decltype(auto) dispatch(F &&f) {
  return static_cast<F &&>(f).template operator()<Value>();
}

template <class F> void use_nested_generic_lambdas(Result value, F &&f) {
  dispatch<true>([&]<bool A> {
    dispatch<true>([&]<bool B> {
      dispatch<true>([&]<bool C> { f(value[0]); });
    });
  });
}

export void use() {
  use_nested_generic_lambdas(Result::build([] {}), [](int) {});
}

// CHECK-LABEL: define linkonce_odr void @_ZNW3API6Result5buildIZW3Use3usevEUlvE_EES0_OT_(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define linkonce_odr void @_ZNW3API26LateMemberTemplateContractIiEC2Ev(
// CHECK: call void @llvm.trap()
// CHECK-LABEL: define linkonce_odr noundef i32 @_ZNKW3API6ResultixIiEEiT_(
// CHECK: call void @llvm.trap()
