// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fcontract-evaluation-semantic=enforce -fsyntax-only -verify=enforce -verify-ignore-unexpected=note -DENFORCE %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fcontract-evaluation-semantic=enforce -fexperimental-new-constant-interpreter -fsyntax-only -verify=enforce -verify-ignore-unexpected=note -DENFORCE %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fcontract-evaluation-semantic=observe -fsyntax-only -verify=observe -verify-ignore-unexpected=note -DOBSERVE %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fcontract-evaluation-semantic=observe -fexperimental-new-constant-interpreter -fsyntax-only -verify=observe -verify-ignore-unexpected=note -DOBSERVE %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -Winvalid-constexpr -Wno-error=invalid-constexpr -fsyntax-only -verify=pot -DPOTENTIAL %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -Winvalid-constexpr -Wno-error=invalid-constexpr -fexperimental-new-constant-interpreter -fsyntax-only -verify=pot -DPOTENTIAL %s
// RUN: %clang_cc1 -std=c++17 -Wno-c++26-extensions -fcontracts -fcontracts-p3097 -fcontract-evaluation-semantic=enforce -fexperimental-new-constant-interpreter -fsyntax-only -verify=cpp17 -DCPP17 %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=ignore -fexperimental-new-constant-interpreter -DPCH_HEADER -emit-pch -o %t.pch %s
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=enforce -fexperimental-new-constant-interpreter -include-pch %t.pch -fsyntax-only -verify=pch -DPCH_USE %s

#ifndef PCH_USE
#ifndef CPP17
namespace std::contracts {
struct __enforced_label_t {};
namespace controls::inline __p4451 {
inline constexpr __enforced_label_t enforced{};
}
} // namespace std::contracts
#endif

void *operator new(__SIZE_TYPE__, void *p) noexcept { return p; }
#endif // !PCH_USE

#ifdef ENFORCE

// 1a. Multiple-inheritance virtual interface `this` adjustment in ExprConstant.
namespace mi_this {
struct Pad { int a = 11; int b = 22; };
struct Base {
  int val = 7;
  constexpr virtual int get() const pre(val == 7) post(r : r == val + 1) { return val; }
  constexpr virtual ~Base() = default;
};
struct Derived : Pad, Base {
  int extra = 99;
  constexpr int get() const override { return val + 1; }
};
constexpr int run() {
  Derived d;
  const Base &b = d;
  return b.get();
}
static_assert(run() == 8);
} // namespace mi_this

// 1b. Non-const overrider mutating parameter must not corrupt const interface postcondition.
namespace param_mutate {
struct Base {
  constexpr virtual int f(const int x) post(r : r == x) { return x; } // enforce-error {{contract failed during execution of constexpr function}}
  constexpr virtual ~Base() = default;
};
struct Derived : Base {
  constexpr int f(int x) override { x += 10; return x; }
};
constexpr int run() {
  Derived d;
  Base &b = d;
  return b.f(5);
}
constexpr int bad = run(); // enforce-error {{must be initialized by a constant expression}}
} // namespace param_mutate

// 3. __builtin_constant_p with failing predicate outside a constant context.
namespace bcp_spec {
constexpr int div_pre(int n) pre(1 / n != 0) { return n; }
int x = __builtin_constant_p(div_pre(0));
} // namespace bcp_spec

// 4. Phase-2 constant-initialization recheck must not see Phase-1 dirty state.
namespace forget_init {
struct Dirty;
extern Dirty d;
constexpr bool check_dirty(const Dirty *p);
struct Dirty {
  int x;
  constexpr Dirty() pre(check_dirty(&d)) : x(1) {} // enforce-error {{contract failed during execution of constexpr function}}
};
constexpr bool check_dirty(const Dirty *p) { return p->x == 1; }
// Under enforce, Phase 1 (ignore) succeeds and sets d.x = 1; Phase 2 must tear
// down and re-create the global block so pre(check_dirty(&d)) sees uninitialized x.
Dirty d; // enforce-error {{initialization of constant-initialized variable failed}}
} // namespace forget_init

// 5. ByteCode PredicateRollback for placement new, pseudo-dtor, memcpy, overflow builtin.
namespace rollback_mutations {
struct Box { int v; };
constexpr bool mutate_in_pred(Box *b, int *x) {
  b->~Box();
  new (b) Box{42};
  int src = 77;
  __builtin_memcpy(x, &src, sizeof(int));
  int out = 0;
  __builtin_add_overflow(*x, 1, &out);
  *x = out;
  return b->v == 42 && *x == 78;
}
constexpr int check(Box *b, int *x) pre(mutate_in_pred(b, x)) {
  return b->v * 100 + *x;
}
constexpr int run() {
  Box b{3};
  int x = 5;
  return check(&b, &x);
}
static_assert(run() == 305);
} // namespace rollback_mutations

// 7. Virtual destructor interface contracts on explicit `b->~B()` and `delete b`.
// D::~D() sets v = 1 before B::~B() runs as a base subobject destructor, so
// non-virtual destruction of D{0} succeeds while virtual destruction through B*
// must fail B::~B()'s interface precondition before D::~D() runs.
namespace virtual_dtor {
struct B {
  int v;
  constexpr B(int v) : v(v) {}
  constexpr virtual ~B() pre(v > 0) {} // enforce-error 2 {{contract failed during execution of constexpr function}}
};
struct D : B {
  constexpr D(int v) : B(v) {}
  constexpr ~D() override { v = 1; }
};
constexpr bool ok_nonvirtual() {
  D d{0};
  return true;
}
static_assert(ok_nonvirtual());

constexpr bool ok_explicit() {
  D *d = new D{1};
  B *b = d;
  b->~B();
  new (d) D{1};
  delete d;
  return true;
}
static_assert(ok_explicit());

constexpr bool bad_explicit() {
  D *d = new D{0};
  B *b = d;
  b->~B();
  new (d) D{1};
  delete d;
  return true;
}
constexpr bool v_exp = bad_explicit(); // enforce-error {{must be initialized by a constant expression}}

constexpr bool bad_delete() {
  B *b = new D{0};
  delete b;
  return true;
}
constexpr bool v_del = bad_delete(); // enforce-error {{must be initialized by a constant expression}}
} // namespace virtual_dtor

// 8a. Variadic virtual function interface contracts in both evaluators.
namespace variadic_virtual {
struct B {
  constexpr virtual int f(int x, ...) pre(x > 0) { return x; } // enforce-error {{contract failed during execution of constexpr function}}
  constexpr virtual ~B() = default;
};
struct D : B {
  constexpr int f(int x, ...) override { return x + 1; }
};
constexpr int ok() {
  D d;
  B &b = d;
  return b.f(3, 10, 20);
}
static_assert(ok() == 4);

constexpr int bad() {
  D d;
  B &b = d;
  return b.f(0, 10, 20);
}
constexpr int v = bad(); // enforce-error {{must be initialized by a constant expression}}
} // namespace variadic_virtual

// 8b. Virtual call via static_cast<Base*>(this) inside Derived ctor.
namespace ctor_devirt {
struct B {
  constexpr virtual int f(int x) pre(x > 0) { return x; } // enforce-error {{contract failed during execution of constexpr function}}
  constexpr virtual ~B() = default;
};
struct D : B {
  int r;
  constexpr D(int x) : r(static_cast<B *>(this)->f(x)) {}
  constexpr int f(int x) override { return x + 1; }
};
static_assert(D(2).r == 3);
constexpr D bad_d(0); // enforce-error {{must be initialized by a constant expression}}
} // namespace ctor_devirt

// 14. const primitive return value result-name mutation rolled back consistently.
namespace const_prim_result {
constexpr const int f(int x) post(r : (const_cast<int &>(r) = 99, r == 99)) {
  return x;
}
static_assert(f(5) == 5);
} // namespace const_prim_result

#endif // ENFORCE

#ifdef OBSERVE

// 6. Nested P4451 enforced violation inside an observe predicate must not be erased.
namespace nested_enforced {
constexpr bool helper(int *p)
    pre<std::contracts::controls::enforced>(p != nullptr) { // observe-error {{contract failed during execution of constexpr function}}
  return *p > 0;
}
constexpr int f(int *p) pre(helper(p)) { return 42; } // observe-warning {{contract failed during execution of constexpr function}}
constexpr int bad = f(nullptr); // observe-error {{must be initialized by a constant expression}}
} // namespace nested_enforced

// 9b. Enclosing constexpr local referenced by a lambda must not repeat observe warning.
namespace local_constexpr_lambda {
constexpr int make_val() pre(false) { return 7; } // observe-warning 1 {{contract failed during execution of constexpr function}}
void run() {
  constexpr int k = make_val();
  auto lam = [] { return k + 1; };
  static_assert(lam() + lam() == 16);
}
} // namespace local_constexpr_lambda

// 12. ClassTemplateArgument constructor violation not dropped when dtor has a terminating contract failure.
namespace nttp_dtor_fail {
struct S {
  int x;
  constexpr S(int v) pre(v > 0) : x(v) {} // observe-warning {{contract failed during execution of constexpr function}}
  constexpr ~S() pre<std::contracts::controls::enforced>(false) {} // observe-error {{contract failed during execution of constexpr function}}
};
template <S s> struct Box {};
Box<S(0)> b; // observe-error {{non-type template argument is not a constant expression}}
} // namespace nttp_dtor_fail

// 13. CondScope temporaries destroyed on failed predicate across loop iterations.
namespace cond_scope_loop {
struct Temp {
  int v;
  constexpr Temp(int x) : v(x) {}
  constexpr ~Temp() {}
};
constexpr bool fail_after_temp(int n) {
  Temp t(n);
  int z = n - n;
  return (1 / z) + t.v > 0;
}
constexpr int loop_fn(int n) {
  int sum = 0;
  for (int i = 0; i < n; ++i) {
    contract_assert(fail_after_temp(i)); // observe-warning {{contract failed during execution of constexpr function}}
    sum += i;
  }
  return sum;
}
static_assert(loop_fn(4) == 6);
} // namespace cond_scope_loop

#endif // OBSERVE

#ifdef POTENTIAL

// 10. -Wno-error=invalid-constexpr emits warning + note, not a hard error.
constexpr int never_const() pre(false) { return 1; } // pot-warning {{constexpr function never produces a constant expression}}
// pot-note@-1 {{contract failed during execution of constexpr function}}

// 15a. Unevaluated sizeof(this) in postcondition must not skip checking.
struct WithSizeofThis {
  constexpr int bad() post(sizeof(this) > 0 && false) { return 1; } // pot-warning {{constexpr function never produces a constant expression}}
  // pot-note@-1 {{contract failed during execution of constexpr function}}
};

#endif // POTENTIAL

#ifdef CPP17

// 2. Pre-C++20 DR1872 ByteCode CallVirt via InterfaceWrapper must not
// dereference a null Expr* when the forwarding CallVirt source is a Decl*.
struct B17 {
  virtual int f(int x) pre(x > 0) { return x; }
};
template <typename Base> struct D17 : Base {
  constexpr int f(int x) { return x + 1; }
};
template <typename T> constexpr int fold_call(T x) {
  D17<B17> d{};
  B17 &b = d;
  return b.f(x); // cpp17-note {{cannot evaluate call to virtual function in a constant expression in C++ standards before C++20}}
}
constexpr int folded = fold_call(2); // cpp17-error {{constexpr variable 'folded' must be initialized by a constant expression}}
// cpp17-note@-1 {{in call to 'fold_call<int>(2)'}}

#endif // CPP17

#if defined(PCH_HEADER) && !defined(PCH_USE)
constexpr int pch_helper(int x) pre(x > 0) { return x + 10; }
constexpr int pch_k = pch_helper(0);
#endif // PCH_HEADER

#ifdef PCH_USE
// 9a. PCH variable evaluated under `ignore` must stay usable under `enforce` in ByteCode.
// pch-no-diagnostics
static_assert(pch_k == 10);
#endif // PCH_USE
