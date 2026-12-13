// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=enforce -Wno-braced-scalar-init -emit-llvm -o /dev/null -verify=expected,term -verify-ignore-unexpected=note %S/braced-init-narrowing-contract.cpp
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=enforce -Wno-braced-scalar-init -O2 -emit-llvm -o /dev/null -verify=expected,term -verify-ignore-unexpected=note %S/braced-init-narrowing-contract.cpp
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=quick_enforce -Wno-braced-scalar-init -emit-llvm -o /dev/null -verify=expected,term -verify-ignore-unexpected=note %S/braced-init-narrowing-contract.cpp
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=quick_enforce -Wno-braced-scalar-init -O2 -emit-llvm -o /dev/null -verify=expected,term -verify-ignore-unexpected=note %S/braced-init-narrowing-contract.cpp
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=observe -Wno-braced-scalar-init -emit-llvm -o /dev/null -verify=expected,obs -verify-ignore-unexpected=note %S/braced-init-narrowing-contract.cpp
// RUN: %clang_cc1 -std=c++26 -triple x86_64-unknown-linux-gnu -fcontracts -fcontract-evaluation-semantic=observe -Wno-braced-scalar-init -O2 -emit-llvm -o /dev/null -verify=expected,obs -verify-ignore-unexpected=note %S/braced-init-narrowing-contract.cpp

// braced-init-narrowing-contract.cpp compiled through code generation, whose
// folds are not manifestly constant-evaluated and so report no contract
// violation: each case is still reported exactly once, under each semantic.
