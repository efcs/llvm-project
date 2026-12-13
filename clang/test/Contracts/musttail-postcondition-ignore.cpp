// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -triple x86_64-unknown-linux-gnu -fsyntax-only -verify %S/musttail-postcondition.cpp

// musttail-postcondition.cpp under the ignore semantic: the musttail return
// is rejected whatever the semantic.
