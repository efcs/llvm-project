// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fexceptions -fcxx-exceptions \
// RUN:   -fvisibility=hidden -triple x86_64-unknown-linux-gnu -emit-llvm -o - %s \
// RUN:   | FileCheck %s --check-prefixes=CHECK,ELF
// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontracts-p3097 -fexceptions -fcxx-exceptions \
// RUN:   -fvisibility=hidden -triple arm64-apple-darwin -emit-llvm -o - %s \
// RUN:   | FileCheck %s --check-prefixes=CHECK,MACHO

namespace std {
namespace contracts {
class contract_violation {
  const void *chain;
};
} // namespace contracts
} // namespace std

// Unrelated overloads and static/template functions must NOT emit
// __handle_contract_violation.
void handle_contract_violation(int) {}
template <class T> void handle_contract_violation(T) {}
template void handle_contract_violation<double>(double);
static void handle_contract_violation(const std::contracts::contract_violation *, int) {}

// Qualifying global replacement under -fvisibility=hidden:
// - ELF emits a strong default-visibility alias in llvm.used.
// - Mach-O emits a strong default-visibility tail-call thunk in llvm.used.
void handle_contract_violation(const std::contracts::contract_violation &v) {
  (void)v;
}

// Descriptor table must be pointer-aligned (align 8 on LP64) with 2 fields
// (0x01 source_location, 0x02 comment -- no wasted 0x03 message field).
// CHECK-DAG: @__clang_contract_desc_basic = internal unnamed_addr constant { [8 x i8], [2 x i64] } { [8 x i8] c"\12\02\01\02\00\00\00\00", [2 x i64] [i64 16, i64 40] }, align 8

// ELF-DAG: @llvm.used = appending global [1 x ptr] [ptr @__handle_contract_violation]
// ELF-DAG: @__handle_contract_violation = alias void (ptr), ptr @_Z25handle_contract_violationRKNSt9contracts18contract_violationE

// MACHO-DAG: @llvm.used = appending global [1 x ptr] [ptr @__handle_contract_violation]
// MACHO-LABEL: define void @__handle_contract_violation(ptr %0)
// MACHO: tail call void @_Z25handle_contract_violationRKNSt9contracts18contract_violationE(ptr %0)
// MACHO: ret void

// noexcept function selects _noexcept entry point with nounwind.
// CHECK-LABEL: define {{.*}}i32 @_Z11noexcept_fni(
// CHECK: call void @__cxa_contract_violation_pre_enforce_pf_noexcept(
int noexcept_fn(int x) noexcept pre(x > 0) { return x; }

// Throwing function selects potentially-throwing entry point (not _noexcept).
// CHECK-LABEL: define {{.*}}i32 @_Z11throwing_fni(
// CHECK: call void @__cxa_contract_violation_pre_enforce_pf(
int throwing_fn(int x) pre(x > 0) { return x; }

// 5-byte coerced struct return with postcondition: must NOT store coerced
// integer wider than 5 bytes back into %retval.
struct FiveBytes { char a[5]; };
// CHECK-LABEL: define {{.*}}@_Z10five_bytesv(
// CHECK-NOT: store i64 {{.*}}, ptr %retval
// CHECK-NOT: store i48 {{.*}}, ptr %retval
FiveBytes five_bytes() post(r: r.a[0] == 1) {
  return FiveBytes{{1, 2, 3, 4, 5}};
}

// bool return with postcondition: staged via i8 mem temp, never loading i8
// directly from an alloca i1.
// CHECK-LABEL: define {{.*}}i1 @_Z8bool_retb(
// CHECK: %contract.retval.mem = alloca i8
bool bool_ret(bool b) post(r: r) { return b; }

// P3097 virtual wrapper: preserves sret / complex returns and suppresses
// devirtualization when interface contracts differ.
struct Big { int x[8]; };
struct Base {
  virtual Big big_fn(int x) pre(x > 0) { return Big{{x}}; }
  virtual _Complex double complex_fn(int x) pre(x > 0) post(r: __real__ r > 0) {
    return x + 1.0i;
  }
};
struct Derived final : Base {
  Big big_fn(int x) override { return Big{{x + 1}}; }
  _Complex double complex_fn(int x) override { return x + 2.0i; }
};

// CHECK-LABEL: define {{.*}}@_Z12call_virtualR7Derived(
// CHECK: call {{.*}}@_ZN4Base6big_fnEi.__contract_wrapper(
// CHECK: call {{.*}}@_ZN4Base10complex_fnEi.__contract_wrapper(
void call_virtual(Derived &d) {
  Base &b = d;
  (void)b.big_fn(1);
  (void)b.complex_fn(1);
}

// Wrapper must inherit sret ABI attribute (critical on AArch64!).
// CHECK-LABEL: define internal void @_ZN4Base6big_fnEi.__contract_wrapper(ptr dead_on_unwind {{.*}}sret(%struct.Big)
// CHECK-LABEL: define internal {{.*}}@_ZN4Base10complex_fnEi.__contract_wrapper(
