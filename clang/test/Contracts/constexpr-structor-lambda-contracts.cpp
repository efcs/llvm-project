// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=observe -verify=expected,observe %s -DBASE
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=enforce -verify=expected,enforce %s -DBASE
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=observe -verify=expected,observe %s -fexperimental-new-constant-interpreter
// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -fcontract-evaluation-semantic=enforce -verify=expected,enforce %s -fexperimental-new-constant-interpreter

// Function contract assertions of a delegating constructor and its target,
// of a destructor, of a user-provided assignment operator, and of a lambda
// called through its conversion to a pointer to function (once) are
// evaluated during constant evaluation.  A destructor's postconditions run
// after its members and bases are destroyed ([expr.call]), so one that reads
// them reads an object outside its lifetime: a contract violation, as a
// predicate that is not a core constant expression.  (The bytecode
// interpreter does not end a base subobject's lifetime when the object is
// destroyed, a defect independent of contracts; the
// base case runs with the tree evaluator only.)

namespace delegating {
struct Delegating {
  int v;
  constexpr Delegating() pre(true) post(v == 2) : Delegating(2) {}
  constexpr Delegating(const int x) pre(x != 3) post(v == x) : v(x) {} // #Delegating
  constexpr Delegating(int, int) : Delegating(3) {}                    // #Delegating2
};
constexpr Delegating delegating;
static_assert(delegating.v == 2);
constexpr Delegating delegating_fails(0, 0); // #delegating-fails
// observe-warning@#Delegating {{contract failed during execution of constexpr function}}
// enforce-error@-2 {{constexpr variable 'delegating_fails' must be initialized by a constant expression}}
// enforce-error@#Delegating {{contract failed during execution of constexpr function}}
// enforce-note@#Delegating2 {{in call to 'Delegating(3)'}}
// enforce-note@-5 {{in call to 'Delegating(0, 0)'}}
} // namespace delegating

namespace destructor {
struct Late {
  int v;
  constexpr Late(int v) : v(v) {}
  constexpr ~Late() pre(this->v == 1) post(this->v == 1) {} // #Late
};
constexpr int g() {
  Late l(1); // #Late-var
  return 0;
}
constexpr int late = g(); // #late
// observe-warning@#Late {{contract failed during execution of constexpr function}}
// enforce-error@-2 {{constexpr variable 'late' must be initialized by a constant expression}}
// enforce-error@#Late {{contract failed during execution of constexpr function}}
// enforce-note@#Late-var 2 {{in call to 'l.~Late()'}}
// enforce-note@-5 2 {{in call to 'g()'}}
// enforce-note@#Late {{read of object outside its lifetime is not allowed in a constant expression}}
// enforce-note@#Late-var {{declared here}}
#ifdef BASE
struct LateBase { int b = 1; };
struct LateDerived : LateBase {
  constexpr ~LateDerived() post(this->b == 1) {} // #LateDerived
};
constexpr int gb() {
  LateDerived d; // #LateDerived-var
  return 0;
}
constexpr int late_base = gb(); // #late-base
// observe-warning@#LateDerived {{contract failed during execution of constexpr function}}
// enforce-error@-2 {{constexpr variable 'late_base' must be initialized by a constant expression}}
// enforce-error@#LateDerived {{contract failed during execution of constexpr function}}
// enforce-note@#LateDerived-var 2 {{in call to 'd.~LateDerived()'}}
// enforce-note@-5 2 {{in call to 'gb()'}}
// enforce-note@#LateDerived {{read of object outside its lifetime is not allowed in a constant expression}}
// enforce-note@#LateDerived-var {{declared here}}
#endif
struct LateOk {
  int v;
  constexpr LateOk(int v) : v(v) {}
  constexpr ~LateOk() post(true) post(sizeof(this->v) == sizeof(int)) {}
};
constexpr int gok() {
  LateOk l(1);
  return 1;
}
static_assert(gok() == 1);
} // namespace destructor

namespace assignment {
struct A {
  int x = 1;
  constexpr A &operator=(const A &o) pre(o.x > 0) post(r : r.x == o.x) { // #A
    x = o.x;
    return *this;
  }
};
constexpr int f(int v) {
  A a, b;
  b.x = v;
  a = b; // #A-assign
  return a.x;
}
static_assert(f(2) == 2);
constexpr int fails = f(0); // #fails
// observe-warning@#A {{contract failed during execution of constexpr function}}
// enforce-error@-2 {{constexpr variable 'fails' must be initialized by a constant expression}}
// enforce-error@#A {{contract failed during execution of constexpr function}}
// enforce-note@#A-assign {{in call to 'a.operator=(b)'}}
// enforce-note@-5 {{in call to 'f(0)'}}
} // namespace assignment

namespace lambdas {
constexpr auto lam = [](int x) pre(x > 0) post(r : r > 1) { return x; }; // #lam
constexpr int (*fp)(int) = lam;
constexpr int b = fp(1); // #b
// observe-warning@#lam {{contract failed during execution of constexpr function}}
// enforce-error@-2 {{constexpr variable 'b' must be initialized by a constant expression}}
// enforce-error@#lam {{contract failed during execution of constexpr function}}
// enforce-note@#b 0-1 {{in call to}}
// enforce-note@#lam 0-1 {{in call to}}
constexpr int c = fp(2);
} // namespace lambdas
