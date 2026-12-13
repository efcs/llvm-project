// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A postcondition result name "_" is name-independent ([basic.scope.scope]:
// a result binding), and [basic.scope.contract] only restricts a
// result-name-introducer that is not name-independent; so it may share the
// name of a parameter "_".  A lambda's, which may also share the name of an
// init-capture "_", is result-name-underscore-lambda.cpp.




// expected-no-diagnostics

int h(int _) post(_ : true);
