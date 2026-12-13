// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fsyntax-only \
// RUN:   -verify=expected %S/../Parser/cxx-contracts.cpp

// P3097 allows contracts on virtual functions: Parser/cxx-contracts.cpp's
// contract behind a virt-specifier is accepted.
