// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %S/astimporter-contracts.cpp %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-pch -o %t/def.ast %t/def.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-obj -o /dev/null -ast-merge %t/def.ast %t/empty.cpp

// Code generation of the functions astimporter-contracts.cpp imports, with
// their contracts and a contract_assert in a body, works.
