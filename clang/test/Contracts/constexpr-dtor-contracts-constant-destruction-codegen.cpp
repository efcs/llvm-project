// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-unknown-linux-gnu -emit-llvm -o %t.ll %S/constexpr-dtor-contracts-constant-destruction.cpp -DCODEGEN
// RUN: FileCheck %S/constexpr-dtor-contracts-constant-destruction.cpp < %t.ll
// RUN: FileCheck %S/constexpr-dtor-contracts-constant-destruction.cpp --check-prefix=NODT < %t.ll

// constexpr-dtor-contracts-constant-destruction.cpp compiled to code under the
// default semantic: a variable whose destruction is not constant because of a
// contract violation is destroyed at exit through its destructor, and one
// whose destructor's contract assertions hold is never destroyed.
