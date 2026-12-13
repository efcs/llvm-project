// RUN: %clangxx -std=c++26 -fcontracts %s %libcxx_flags -o %t && %t
// RUN: %clangxx -std=c++26 -fcontracts -O2 %s %libcxx_flags -o %t.O2 && %t.O2

// A virtual call in a destructor's precondition resolves to the destructor's
// own class's final overrider ([class.cdtor]): the destructor has begun, so
// the vtable pointer is set to the class's vtable before the precondition is
// checked, also for an empty body and a function-try-block.
// dtor-pre-virtual-call-vptr-codegen.cpp checks the IR.
//
// Each check runs at -O0 and at -O2.

struct P {
  virtual int id() const { return 1; }
  ~P() pre(id() == 1) {}
};
struct D : P {
  int id() const override { return 2; }
};
struct PB {
  virtual int id() const { return 1; }
  ~PB() pre(id() == 1) { asm volatile(""); }
};
struct DB : PB {
  int id() const override { return 2; }
};
struct PT {
  virtual int id() const { return 1; }
  ~PT() pre(id() == 1) try {
  } catch (...) {
  }
};
struct DT : PT {
  int id() const override { return 2; }
};

int main() {
  { D d; }
  { DB d; }
  { DT d; }
}
