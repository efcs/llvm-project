// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fsyntax-only \
// RUN:   -verify=allowed %S/contract-complete-class-late-parse.cpp

// P3097 allows contracts on virtual functions, so every case of
// contract-complete-class-late-parse.cpp -- a contract behind a virt-specifier
// naming a member declared after it -- is accepted with no diagnostic.
