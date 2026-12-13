// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// Function contract specifiers on the less common declarator shapes: a
// conversion function, a ref-qualified noexcept call operator, several
// function declarators in one declaration, and a later member declarator
// with a virt-specifier after one with a contract (the parser state of one
// member declarator must not leak into the next).  A predicate in a class
// may use the class as a complete type (it is a complete-class context,
// [class.mem.general]).

struct Widget {
  int value;

  explicit operator bool() const pre(this->value >= 0);
  int operator()(const int input) const & noexcept pre(input > 0)
      post(input >= 0);

  bool sized() pre(sizeof(Widget) > 0);
  static bool sized_static() pre(sizeof(Widget) == sizeof(int));
  bool aligned() const post(r : r == (alignof(Widget) > 0));
};

int first(int x) pre(x > 0), second(const int y) post(r : r > y);
int third(), fourth(int z) pre(z != 0), fifth();

struct Base {
  virtual int g();
  virtual int h();
};

struct Derived : Base {
  int f() pre(true), g() override;
  int k() pre(true), h() override final;
  int m() post(r : r > 0), n() pre(true);
};

struct Nested {
  struct Inner {
    int f() pre(sizeof(Nested) > 0 && sizeof(Inner) > 0);
  };
  int later;
};
