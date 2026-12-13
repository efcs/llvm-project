// RUN: %clang_cc1 -std=c++26 -fcontracts -fblocks -Wno-objc-root-class -fsyntax-only -verify %s
// expected-no-diagnostics

// contract_assert is a statement wherever Objective-C++ allows one: in an
// Objective-C method body and in a block.

@interface ContractObject
- (int)check:(int)value;
@end

@implementation ContractObject
- (int)check:(int)value {
  contract_assert(value > 0);
  return value;
}
@end

int check_block(int value) {
  int (^block)(int) = ^(int v) {
    contract_assert(v > 0);
    return v;
  };
  return block(value);
}
