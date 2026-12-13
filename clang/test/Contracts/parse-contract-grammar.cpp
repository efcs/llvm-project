// RUN: %clang_cc1 -std=c++26 -fsyntax-only -verify=expected,base -verify-ignore-unexpected=note %s -fcontracts

// Parsing the contract grammar, one namespace per shape: the basic form,
// trailing return types, virtual and defaulted/deleted/pure functions,
// pre/post result names, requires-clauses, and the declarations
// that are ambiguous with something else.

namespace parsing_basic_test {
  int f(const int x)
  pre (x >= 0)
  post (r: r > x); // r is the return value

  struct A {
    bool empty() const noexcept;
    void clear()
      post (empty()); // return value is optional
  };
}

namespace parsing_trailing_return_type_test {
  auto f() -> int pre(true);

  struct S1 {
    auto g() const & noexcept -> int
      pre(true);
  };
}

// A contract on a virtual function parses, and is then ill-formed
// ([dcl.contract.func]).
namespace parsing_virtual_test {
  struct A {
    virtual void f(int i) // base-error {{virtual function 'f' cannot have a function-contract-specifier}}
      pre(i >= 0);
  };

  struct B : A {
    void f(int i) override final // base-error {{virtual function 'f' cannot have a function-contract-specifier}}
      pre(i >= 0);
  };

  struct C : A {
    void f(int i) override // base-error {{virtual function 'f' cannot have a function-contract-specifier}}
      pre(i >= 0) = 0;
  };
}

namespace parsing_default_delete_pure_test {
  const bool a = true, b = true, c = true;

  struct X {
    // Parsed, and then ill-formed ([dcl.contract.func]).
    X() pre(a) = default; // expected-error {{defaulted on its first declaration cannot have a function-contract-specifier}}
    X(const X&) pre(b) = delete; // expected-error {{deleted function 'X' cannot have a function-contract-specifier}}
    virtual void f() pre(c) = 0; // base-error {{virtual function 'f' cannot have a function-contract-specifier}}
  };
}

namespace parsing_pre_post_names_test {
  void f(bool pre, bool post)
  pre(pre) pre(post);
}

namespace parsing_requires_clause_test {
  template <typename T> concept C = true;

  template <typename T>
  auto g(T x) -> bool
    requires C<T>
    pre (x > 0);
}

namespace parsing_ambig1_test {
  const bool a = true;
  using pre = int;

  auto f() -> pre pre(a);
  // pre is the return type, pre(a) the precondition
}

namespace parsing_ambig2_test {
  const bool a = true;
  template <typename T> struct pre {};
  using post = int;

  auto g() -> pre<post> pre(a);
  // pre<post> is the return type, pre(a) the precondition
}

namespace parsing_ambig3_test {
  constexpr bool a = true;
  constexpr bool pre(bool) { return true; }

  template <typename T>
  void f1() requires (pre(a));
  // just a requires clause, no postcondition

  using b = bool;

  template <typename T>
  void f2() requires ((b)pre(a));
  // just a requires clause, no postcondition

  template <typename T>
  void f3() requires (a) pre(a);
  // pre(a) is a postcondition
}

namespace parsing_ambig_test4 {
  constexpr int a = 1;
  constexpr int b = 2;
  constexpr int c = 0;
  constexpr int pre(int i) { return i; }

  template <typename T>
  void f() requires (a < b > pre(c)); // expected-error {{chained comparison 'X < Y > Z' does not behave the same as a mathematical expression}}
  // just a requires clause, no postcondition

  template <typename T> constexpr bool d = true;
  using e = char;

  template <typename T>
  void g() requires d < e > pre(c);
  // d<e> is a bool variable template, pre(c) is the precondition
}

int main() {

}

