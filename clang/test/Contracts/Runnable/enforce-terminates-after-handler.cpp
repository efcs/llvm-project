// RUN: %clangxx -std=c++26 %s -fcontracts -fcontract-evaluation-semantic=enforce %libcxx_flags -o %t
// RUN: %t

// Under the enforce semantic the violation handler is called once, with the
// violation's kind, semantic, terminating-ness and detection mode, and when
// it returns the program is terminated in an implementation-defined way
// ([basic.contract.eval]): here it aborts, rather than calling
// std::terminate or returning to the caller.

#include <contracts>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <exception>

using namespace std::contracts;

int handler_calls = 0;
bool handler_ok = false;

void handle_contract_violation(const contract_violation &v) {
  ++handler_calls;
  handler_ok = v.semantic() == evaluation_semantic::enforce &&
               v.is_terminating() && v.kind() == assertion_kind::pre &&
               v.detection_mode() == detection_mode::predicate_false;
}

void f(int x) pre(x > 0) {}

int main() {
  std::set_terminate([] { std::_Exit(3); });
  std::signal(SIGABRT, [](int) {
    std::_Exit(handler_calls == 1 && handler_ok ? 0 : 2);
  });
  f(1);
  f(0);
  std::fprintf(stderr, "the program should have been terminated\n");
  return 1;
}
