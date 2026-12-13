// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu \
// RUN:   -emit-llvm -o - %S/definition-omits-lambda-predicate.cpp \
// RUN:   | FileCheck %S/definition-omits-lambda-predicate.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -triple x86_64-linux-gnu \
// RUN:   -emit-llvm -o - %S/definition-omits-lambda-predicate.cpp \
// RUN:   | FileCheck --check-prefix=INL %S/definition-omits-lambda-predicate.cpp

// definition-omits-lambda-predicate.cpp, code-generated: the definition and
// the specialization call the first declaration's closure type.
