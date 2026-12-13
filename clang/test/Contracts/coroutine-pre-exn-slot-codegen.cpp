// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=observe -triple x86_64-unknown-linux-gnu -fcxx-exceptions -fexceptions -emit-llvm -disable-llvm-passes -o - %s | FileCheck %s

// A coroutine's precondition whose evaluation may throw has a landing pad
// ahead of llvm.coro.begin, which creates the exception slots there.  They
// are kept out of the coroutine frame: CoroSplit would otherwise
// copy them into it at coro.begin, and a later landing pad writing the
// frame's copy would leave the resume of the exception reading the ramp's
// stale slot.  Runnable/coroutine-observe-pre-exn-slot-run.cpp runs it.

namespace std {
template <class R, class... A> struct coroutine_traits {
  using promise_type = typename R::promise_type;
};
template <class P = void> struct coroutine_handle;
template <> struct coroutine_handle<void> {
  static coroutine_handle from_address(void *) noexcept;
  coroutine_handle() = default;
  template <class P> coroutine_handle(coroutine_handle<P>) noexcept;
};
template <class P> struct coroutine_handle : coroutine_handle<void> {
  static coroutine_handle from_address(void *) noexcept;
  static coroutine_handle from_promise(P &) noexcept;
};
struct suspend_always {
  bool await_ready() noexcept;
  void await_suspend(coroutine_handle<>) noexcept;
  void await_resume() noexcept;
};
} // namespace std

bool check();
void may_throw();

struct Task {
  struct promise_type {
    promise_type();
    Task get_return_object();
    struct InitialAwaiter {
      bool await_ready();
      void await_suspend(std::coroutine_handle<>);
      void await_resume() { may_throw(); }
    };
    InitialAwaiter initial_suspend();
    std::suspend_always final_suspend() noexcept;
    void return_void();
    void unhandled_exception();
  };
};

Task lazy() pre(check()) { co_await std::suspend_always{}; }

// CHECK-LABEL: define {{.*}} @_Z4lazyv(
// CHECK-DAG: %exn.slot = alloca ptr, align 8, !coro.outside.frame
// CHECK-DAG: %ehselector.slot = alloca i32, align 4, !coro.outside.frame
// CHECK: {{call|invoke}} {{.*}}i1 @_Z5checkv()
// CHECK: call token @llvm.coro.id(

// Without a precondition, nothing changes.
Task plain() { co_await std::suspend_always{}; }

// CHECK-LABEL: define {{.*}} @_Z5plainv(
// CHECK-NOT: !coro.outside.frame
// CHECK: call token @llvm.coro.id(
