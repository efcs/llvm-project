// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/S.cppm -emit-module-interface -o %t/S.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/A.cppm -fmodule-file=S=%t/S.pcm -emit-module-interface -o %t/A.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/B.cppm -fmodule-file=S=%t/S.pcm -fmodule-file=A=%t/A.pcm -emit-module-interface -o %t/B.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-unknown-linux-gnu %t/Use.cpp \
// RUN:   -fmodule-file=S=%t/S.pcm -fmodule-file=A=%t/A.pcm -fmodule-file=B=%t/B.pcm -emit-llvm -o - | FileCheck %s
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/S.cppm -emit-reduced-module-interface -o %t/S-r.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/A.cppm -fmodule-file=S=%t/S-r.pcm -emit-reduced-module-interface -o %t/A-r.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts %t/B.cppm -fmodule-file=S=%t/S-r.pcm -fmodule-file=A=%t/A-r.pcm -emit-reduced-module-interface -o %t/B-r.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -triple x86_64-unknown-linux-gnu %t/Use.cpp \
// RUN:   -fmodule-file=S=%t/S-r.pcm -fmodule-file=A=%t/A-r.pcm -fmodule-file=B=%t/B-r.pcm -emit-llvm -o - | FileCheck %s

// An importer instantiates class template members whose contracts were
// declared in one module and first used from inline functions of a second
// module that re-exports it.  A predicate calling a hidden, ABI-tagged
// function from a global module fragment instantiates and emits that function
// in the importer rather than referring to it, and a contract_assert in an
// imported generic lambda is checked.

//--- fancy_ptr.h
template <class T> struct fancy_ptr {
  T *value = nullptr;
};
template <class T>
inline __attribute__((visibility("hidden"), exclude_from_explicit_instantiation,
                      abi_tag("nested_contract")))
bool operator==(const fancy_ptr<T> &ptr, decltype(nullptr)) {
  return ptr.value == nullptr;
}

//--- S.cppm
module;
#include "fancy_ptr.h"
export module S;
export using ::fancy_ptr;
export using ::operator==;

//--- A.cppm
export module A;
import S;

export template <class T> struct Buffer {
  Buffer() post(size() == 1) {}
  unsigned size() const { return 1; }
  void trim_front(const unsigned pos) noexcept pre(pos <= size()) {}
};

export template <class T> struct ImportedNestedContractCall {
  fancy_ptr<T> ptr;
  ImportedNestedContractCall() post(!static_cast<bool>(*this)) {}
  explicit operator bool() const post(result : result == !(ptr == nullptr)) {
    return ptr.value != nullptr;
  }
};

//--- B.cppm
export module B;
export import A;

export struct Holder {
  Buffer<char> buffer;
};
export inline void use_from_imported_body(Buffer<char> &buffer) {
  buffer.trim_front(0);
}
export inline Buffer<char> construct_from_imported_body() {
  return Buffer<char>();
}
export inline void assert_from_imported_generic_lambda(int x) {
  [](auto v) { contract_assert(v > 0); }(x);
}

//--- Use.cpp
import B;
void use(Buffer<char> &buffer) {
  use_from_imported_body(buffer);
  (void)construct_from_imported_body();
  assert_from_imported_generic_lambda(1);
  (void)ImportedNestedContractCall<int>{};
}

// CHECK-NOT: declare {{.*}}nested_contract
// CHECK-DAG: define {{.*}} @_ZNW1A6BufferIcE10trim_frontEj(
// CHECK-DAG: define {{.*}} @_ZNW1A6BufferIcEC2Ev(
// CHECK-DAG: define {{.*}}nested_contract
// CHECK-NOT: declare {{.*}}nested_contract
