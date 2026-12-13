// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A1: [*this]() mutable must still constify 'this' inside its own contracts.
struct A1 {
  int m = 0;
  void f() {
    [*this]() mutable { contract_assert(++m); }(); // expected-error {{cannot assign to non-static data member because it is considered 'const' inside of a contract}}
    [*this]() mutable pre(++m) {}(); // expected-error {{cannot assign to non-static data member because it is considered 'const' inside of a contract}}
    contract_assert([*this]() mutable { contract_assert(++m); return true; }()); // expected-error {{cannot assign to non-static data member because it is considered 'const' inside of a contract}}
    [*this]() mutable { contract_assert([&] { ++m; return true; }()); }(); // expected-error {{cannot assign to non-static data member because it is considered 'const' inside of a contract}}
  }
};

// A2: [*this]() mutable copy-capture FieldDecl is not constified; local class
// inside a contract does not inherit outer contract constification.
struct A2 {
  int m = 0;
  constexpr int g() {
    contract_assert([*this]() mutable { ++m; return m == 1; }());
    contract_assert([*this]() mutable { return [&] { ++m; return m == 1; }(); }());
    contract_assert([] {
      struct Local {
        int z = 0;
        void h() { [&] { ++z; }(); }
      };
      return true;
    }());
    return m;
  }
};
static_assert(A2{}.g() == 0);

// A3: DMIs in class templates and out-of-line member contracts with [*this] mutable.
template <class U>
struct A3_DMI { // expected-note {{in instantiation of default member initializer 'A3_DMI<int>::bad' requested here}}
  U m = 0;
  int ok = [this] { contract_assert([*this]() mutable { ++m; return true; }()); return 1; }();
  int bad = [this] { contract_assert(++m); return 1; }(); // expected-error {{read-only variable is not assignable}} expected-note {{while substituting into a lambda expression here}} expected-note {{within contract context introduced here}}
};
A3_DMI<int> a3_dmi; // expected-note {{in evaluation of exception specification for 'A3_DMI<int>::A3_DMI' needed here}}

struct A3_OOL {
  int m = 0;
  void f() pre([*this]() mutable { ++m; return true; }());
};
void A3_OOL::f() {}

// A4: Postcondition containing a lambda with parameters must not falsely
// require the enclosing function's parameter to be const on redeclaration.
void a4_fn(int a) post([](const int q) { return q > 0; }(1));
void a4_fn(int a);

// A5: Non-generic lambda inside a template checks postcondition params upon
// instantiation, and lambda contract substitution is not SFINAE.
template <class T>
void a5_param() {
  auto l = [](T x) post(x > 0) { return x; }; // expected-error {{parameter 'x' referenced in contract postcondition must be declared const}} expected-note {{parameter of type 'int' is declared here}}
  l(1);
}
template void a5_param<int>(); // expected-note {{in instantiation of function template specialization 'a5_param<int>' requested here}}

// A7: Inner explicit [&x] across contract must not constify outer [&] lambda.
template <class T>
void a7_outer(T x) {
  [&]() {
    contract_assert([&x]() { return x > 0; }());
    ++x;
  }();
}
template void a7_outer<int>(int);

// A8: Lambda's own pre/post in ctor/dtor body vs nested contract in ctor pre.
struct A8 {
  int m = 0;
  A8() { [this]() pre(m > 0) {}(); }
  ~A8() { [this]() post(m > 0) {}(); }
};
struct A8_Bad {
  int m = 0;
  A8_Bad() pre([this] { contract_assert(m > 0); return true; }()) {} // expected-error {{cannot access non-static member 'm' in the precondition of a constructor because no object is within its lifetime there}}
};

// A9: Generic lambda defined outside contract_assert called inside it must not
// inherit the active contract scope.
struct A9_H { static int sm; };
void a9_fn() {
  auto gl = [](auto y) {
    ++decltype(y)::sm;
    return true;
  };
  contract_assert(gl(A9_H{}));
}

// A11: Structured binding inside deduced-return postcondition lambda.
struct A11_P { int a, b; };
auto a11_fn() post(r : [&] { auto [a, b] = r; return a + b > 0; }()) {
  return A11_P{1, 2};
}

// A12: NTTP of function reference type must not produce invalid `void() const`;
// dependent `template<class T, T R>` instantiated with `int&` must be constified.
void a12_target();
template <auto &R> void a12_fn_ref() pre((R(), true)) {}
template void a12_fn_ref<a12_target>();

int a12_global = 0;
template <class T, T R> void a12_dep_ref() pre(++R) {} // expected-error {{cannot assign to variable 'a12_global' because it is considered 'const' inside of a contract}}
template void a12_dep_ref<int &, a12_global>(); // expected-note {{in instantiation of function template specialization}}

// A14: Standalone (void)x in postcondition lambda is discarded-value (not odr-use);
// leading non-pack params before a trailing pack are still checked on redecl.
void a14_void_cast(int x) post([&] { (void)x; return true; }()) {}

template <class T, class... Ts> void a14_pack(const T a, Ts...) post(a > 0);
template <class T, class... Ts> void a14_pack(T a, Ts...) {} // expected-note {{parameter of type 'int' is declared here}}
void a14_use() { a14_pack<int>(1, 2, 3); } // expected-error@114 {{parameter 'a' referenced in contract postcondition must be declared const}}
                                           // expected-note@-1 {{in instantiation of function template specialization}}
