// RUN: %clang_cc1 -std=c++26 -fcontracts -fcontract-evaluation-semantic=quick_enforce -fblocks -Wno-objc-root-class -triple x86_64-unknown-linux-gnu -emit-llvm -o - %s | FileCheck %s

// A contract_assert in an Objective-C method body and in a block is checked
// there.

@interface ContractObject
- (int)check:(int)value;
@end

@implementation ContractObject
// CHECK-LABEL: define internal noundef i32 @"\01-[ContractObject check:]"
// CHECK: icmp sgt i32 %{{.*}}, 0
// CHECK: call void @llvm.trap()
- (int)check:(int)value {
  contract_assert(value > 0);
  return value;
}
@end

// CHECK-LABEL: define internal noundef i32 @___Z11check_blocki_block_invoke
// CHECK: icmp sgt i32 %{{.*}}, 0
// CHECK: call void @llvm.trap()
int check_block(int value) {
  int (^block)(int) = ^(int v) {
    contract_assert(v > 0);
    return v;
  };
  return block(value);
}
