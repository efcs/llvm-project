// RUN: %clangxx_asan %s -g0 -ffile-prefix-map=%S=/mapped -o %t
// RUN: %run %t 2>&1 | FileCheck %s
// RUN: %clangxx_asan %s -g0 -fmacro-prefix-map=%S=/mapped -o %t
// RUN: %run %t 2>&1 | FileCheck %s

// -ffile-prefix-map and -fmacro-prefix-map remap the module name ASan records
// for a global, which its description of the global ("defined in") prints,
// as they remap __FILE__.  -g0 keeps the description to the recorded module
// name rather than a location read from debug information.

#include <sanitizer/asan_interface.h>
#include <stdio.h>

char XXX[10];

int main() {
  fprintf(stderr, "__FILE__ is %s\n", __FILE__);
  __asan_describe_address(XXX + 10);
  return 0;
}

// CHECK: __FILE__ is /mapped/global-location-prefix-map.cpp
// CHECK: global variable 'XXX' defined in '/mapped/global-location-prefix-map.cpp'
