// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fsyntax-only \
// RUN:   -verify=expected %S/parse-contract-grammar.cpp

// P3097 allows contracts on virtual functions: parse-contract-grammar.cpp's
// virtual cases, behind a virt-specifier and before a pure-specifier, are
// accepted, and only its defaulted and deleted functions are diagnosed.
