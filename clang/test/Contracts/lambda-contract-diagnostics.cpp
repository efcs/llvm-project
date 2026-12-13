// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify %s -fcontracts

// Diagnostics for contracts on lambdas: what a lambda's own pre/post may
// name, and what it may not.



namespace test_two {
  void odr_use(const void*);
  void f(int x) {
    (void)[&]() // expected-error {{'x' is used only in contract assertions}} expected-note {{add 'x' to the capture list}}
      pre( // expected-note {{within contract context introduced here}}
      x // expected-note {{required here}}
      ) { };
    (void)[&]() pre(x) { odr_use(&x);};
  }
}

namespace ConstificationDoesntApplyToLambdaLocal {

void foo(int x) {
  contract_assert([](int y) {
    int z = 42;
    ++y; // OK,
    ++z; // OK, it's a local
    return true;
  }(42));
  contract_assert([&](int y) {
    ((void)x);
    ++y;
    ++x; // expected-error {{cannot assign to a variable captured by reference which was captured as const because it is inside a contract}}
    return true;
  }(42));
}

} // namespace ConstificationDoesntApplyToLambdaLocal


int f(bool b) {
  contract_assert([&] { int z = 101; [&]() { return z; }(); return b; }());
}
template <class T, class U>
struct AssertSame;

template <class T>
struct AssertSame<T, T> {
  AssertSame();
    ~AssertSame();
};

template <class T>
struct AssertConstRef;

template <class T>
struct AssertConstRef<const T&> {
  AssertConstRef();
  ~AssertConstRef();
};


template <class T>
struct AssertNonConstRef;

template <class T>
struct AssertNonConstRef<T&> {
  AssertNonConstRef();
  ~AssertNonConstRef();
  static_assert(!__is_const(T), "");
};


namespace DeclTypeHasConst {


int global = 42;

void f(int p) {
  static int z = 42;
  struct A {
    int a = 42;
    const int b = 101;
    int c = -1;

  } v;
  auto &[a, b, c] = v;
  contract_assert(&a == &v.a);

  AssertSame<decltype((v)),  A&>{};
  contract_assert([&]() {
    AssertSame<decltype((v)), const A&>{};
    return true;
  }());
}
} // namespace DeclTypeHasConst

namespace Other {
void f(int x) {
  int a; contract_assert([&] {
    ++a; // expected-error {{cannot assign to a variable captured by reference which was captured as const because it is inside a contract}}
    using T = decltype((a));
    AssertConstRef<T>{};
    return true;
  }()
);
}

} // namespace Other


namespace CaptureByRef {
void foo(bool b) {
  contract_assert([&]() {  return b; }());

}
} // end namespace CaptureByRef

namespace CaptureByVal {
template <class T>
constexpr bool is_const(T &&) {
  return __is_const(T);
}
void foo(bool b) {
  contract_assert([=]() { return b; }());
  contract_assert([=]() mutable {
    static_assert(!is_const(b));
    return b;
  }());
}
} // CaptureByVal

namespace NestedCapture {
void f(bool b) {
  contract_assert([&]() {
    return [&]() {
      return b;
    }();
  }());

  [&]() { // expected-error {{'b' is used only in contract assertions}} expected-note {{add 'b' to the capture list}}
    contract_assert([&]() { // expected-note {{within contract}}
      return b; // expected-note {{required here}}
    }());
  }();
}
}
namespace CrashTest {
void bar(bool b) { [&]() {  // expected-error {{'b' is used only in contract assertions}} expected-note {{add 'b' to the capture list}}
  contract_assert(b); // expected-note {{required here}} expected-note {{within contract}}
}(); }
} // namespace CrashTest

namespace DoubleDeep {

  void foo(int a);
  void foo(int a) {
    [&](int y) {
      ++y;
      [&] (int x) { // expected-error {{'a' is used only in contract assertions}} expected-note {{add 'a' to the capture list}}
        ++y;
        ++x;
        contract_assert( // expected-note {{within contract context introduced here}}
          [&]
          (int v) {
            ++y; // expected-error {{inside a contract}}
            ++x; // expected-error {{inside a contract}}
            ++a; // expected-error {{inside a contract}} expected-note {{required here}}
            ++v; // OK

          return [&](int w) {
            ++a; // expected-error {{inside a contract}}
            ++x; // expected-error {{inside a contract}}
            ++y; // expected-error {{inside a contract}}
            ++v; // OK
            ++w; // OK
            return true;
          }(42);
        }(12));
      }(y);
    }(a);
  }
} // namespace DoubleDeep

namespace MemberRef {
struct A {
  int x;
  void f();
};

void A::f() {
  contract_assert([&] {
    [&]() {
      ++x; // expected-error {{inside of a contract}}
    }();
    return true;
  }());
}
} // namespace MemberRef


namespace CaptureThisByRef {
  struct A {
    int x;
    void f() {
      // decltype(this) does not capture `this` (it is not an odr-use), so
      // the outer lambda captures it only for the contract assertion
      // and so must capture it explicitly.
      [&] { // expected-error {{'this' is used only in contract assertions and must be captured explicitly}} \
            // expected-note {{add 'this' to the capture list}}
        AssertSame<decltype(this), A*>{};
        contract_assert([&]() { // expected-note {{within contract context introduced here}}
          AssertSame<decltype((this)), const A*>{};
          ++x; // expected-error {{inside of a contract}} \
               // expected-note {{capture of 'this' is required here}}

          struct U {
            int z = 42;
            void f() {
              ++z;
            }
          };
          return true;
        }());
      }();
    }
  };
}
