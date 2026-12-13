//===----------------------------------------------------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

// UNSUPPORTED: c++03, c++11, c++14, c++17, c++20
// UNSUPPORTED: gcc

// XFAIL: has-no-cxx-module-support

// <chrono> declares `using namespace literals::chrono_literals;` in
// std::chrono ([time.syn]).  The module exports that using-directive, so
// after `using namespace std::chrono;` the chrono literals are found.

// C++20 modules are incompatible with Clang modules
// ADDITIONAL_COMPILE_FLAGS: -fno-modules

// MODULE_DEPENDENCIES: std.compat

import std.compat;

int main(int, char**) {
  using namespace std::chrono;
  return !(1h == 3600s && 2ms == milliseconds(2));
}
