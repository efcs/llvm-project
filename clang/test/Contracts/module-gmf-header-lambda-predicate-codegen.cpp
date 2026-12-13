// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %S/module-gmf-header-lambda-predicate.cpp %t
// RUN: cd %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface A.cppm -o A.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface B.cppm -o B.pcm
// RUN: %clang_cc1 -std=c++26 -fcontracts -fmodule-file=A=A.pcm \
// RUN:   -fmodule-file=B=B.pcm -emit-llvm -o /dev/null -verify use-ab.cpp

// module-gmf-header-lambda-predicate.cpp's declarations merged from two
// module units' global module fragments, code-generated.
