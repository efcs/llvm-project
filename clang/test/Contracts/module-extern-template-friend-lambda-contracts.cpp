// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/J.cppm -fmodule-output=%t/J.pcm -o %t/J.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/J-impl.cpp -o %t/J-impl.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fprebuilt-module-path=%t %t/main.cpp %t/J.o %t/J-impl.o -o %t/a.out
// RUN: %t/a.out
// RUN: rm -f %t/*.pcm %t/*.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fmodules-reduced-bmi -fprebuilt-module-path=%t -c %t/J.cppm -fmodule-output=%t/J.pcm -o %t/J.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -Wno-unused-command-line-argument -fprebuilt-module-path=%t -c %t/J-impl.cpp -o %t/J-impl.o
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe %libcxx_flags -fprebuilt-module-path=%t %t/main.cpp %t/J.o %t/J-impl.o -o %t/b.out
// RUN: %t/b.out

// Through a module interface: a function template with an extern template
// declaration, explicitly instantiated in an implementation unit; hidden
// friends (one a template) with contracts; inline functions whose
// predicates are lambdas with each kind of capture; and a noexcept function.

//--- J.cppm
export module J;

export namespace edge {
template <typename T> T externalized(const T x) pre(x > T{}) post(r : r >= x) {
  return x;
}
extern template int externalized<int>(const int);

struct FriendBox {
  int value;
  friend int friend_value(const FriendBox &box) pre(box.value > 0)
      post(r : r >= box.value) {
    return box.value;
  }
  template <typename T>
  friend T friend_template(const FriendBox &box, const T extra)
      pre(extra >= T{}) post(r : r >= extra) {
    return static_cast<T>(box.value) + extra;
  }
};

inline int lambda_checked(const int x) pre(([x] { return x > 0; })())
    post(r : ([x](const int y) { return y >= x; })(r)) {
  return x;
}
inline int lambda_by_ref_checked(const int x) pre(([&x] { return x > 0; })()) {
  return x;
}
inline int lambda_implicit_copy_checked(const int x)
    pre(([=] { return x > 0; })()) {
  return x;
}
inline int lambda_implicit_ref_checked(const int x)
    pre(([&] { return x > 0; })()) {
  return x;
}
inline int noexcept_checked(const int x) noexcept pre(x > 0) post(r : r >= x) {
  return x;
}
} // namespace edge

//--- J-impl.cpp
module J;
template int edge::externalized<int>(const int);

//--- main.cpp
import J;
#include <contracts>

static int reported = 0;
void handle_contract_violation(const std::contracts::contract_violation &) {
  ++reported;
}

static void expect(int n) {
  if (reported != n)
    __builtin_abort();
}

int main() {
  edge::externalized(0); // the explicit instantiation's pre fails
  expect(1);
  edge::externalized(0L); // an implicit instantiation's pre fails
  expect(2);
  edge::FriendBox box{0};
  friend_value(box); // pre fails
  expect(3);
  friend_template(box, -1); // pre fails; post (-1 >= -1) holds
  expect(4);
  edge::lambda_checked(0);
  edge::lambda_by_ref_checked(0);
  edge::lambda_implicit_copy_checked(0);
  edge::lambda_implicit_ref_checked(0);
  expect(8);
  edge::noexcept_checked(0); // pre fails, observed
  expect(9);
}

// REQUIRES: contracts-libcxx, native
