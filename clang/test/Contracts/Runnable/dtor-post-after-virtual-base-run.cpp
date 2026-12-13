// RUN: %clangxx -std=c++26 -fcontracts %s %libcxx_flags -o %t && %t
// RUN: %clangxx -std=c++26 -fcontracts -O2 %s %libcxx_flags -o %t.O2 && %t.O2
// RUN: %clangxx -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -Xclang -mno-constructor-aliases %s %libcxx_flags -o %t.na && %t.na

// A destructor's postconditions are evaluated on normal exit from the
// destructor ([expr.call]), after every subobject has been destroyed: for
// a complete object, its virtual bases too.  The complete-object
// destructor of a class with virtual bases and a postcondition runs the
// body itself rather than calling the base-object one, which destroys no
// virtual base.  As a base subobject the virtual base is not the
// destructor's to destroy: the most derived class destroys it afterwards
// ([class.dtor]).
//
// dtor-post-after-virtual-base-codegen.cpp checks the IR.

int vbase_gone = 0, member_gone = 0, pres = 0, posts = 0;
int seen_vbase = -1, seen_member = -1;

bool pre_hit() { ++pres; return true; }
bool post_hit() {
  ++posts;
  seen_vbase = vbase_gone;
  seen_member = member_gone;
  return true;
}

struct V {
  ~V() { ++vbase_gone; }
};
struct M {
  ~M() { ++member_gone; }
};
struct S : virtual V {
  M m;
  ~S() pre(pre_hit()) post(post_hit()) {}
};
struct T : S {
  ~T() {}
};

int main() {
  { S s; }
  if (pres != 1 || posts != 1 || seen_vbase != 1 || seen_member != 1 ||
      vbase_gone != 1)
    return 1;

  vbase_gone = member_gone = pres = posts = 0;
  { T t; }
  if (pres != 1 || posts != 1 || seen_vbase != 0 || seen_member != 1 ||
      vbase_gone != 1)
    return 2;
  return 0;
}
