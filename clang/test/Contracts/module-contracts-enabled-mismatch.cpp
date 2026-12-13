// RUN: rm -rf %t
// RUN: mkdir -p %t
// RUN: split-file %s %t
// RUN: cd %t
// RUN: %clang_cc1 -std=c++26 -fcontracts -emit-module-interface on.cppm -o on.pcm
// RUN: %clang_cc1 -std=c++26 -emit-module-interface off.cppm -o off.pcm
// RUN: not %clang_cc1 -std=c++26 -fmodule-file=M=on.pcm -fsyntax-only use.cpp 2>&1 | FileCheck --check-prefix=ON-OFF use.cpp
// RUN: not %clang_cc1 -std=c++26 -fcontracts -fmodule-file=M=off.pcm -fsyntax-only use.cpp 2>&1 | FileCheck --check-prefix=OFF-ON use.cpp
// RUN: %clang_cc1 -std=c++26 -fcontracts -x c++-header -emit-pch on.h -o on.pch
// RUN: %clang_cc1 -std=c++26 -x c++-header -emit-pch off.h -o off.pch
// RUN: not %clang_cc1 -std=c++26 -include-pch on.pch -fsyntax-only use-pch.cpp 2>&1 | FileCheck --check-prefix=ON-OFF use-pch.cpp
// RUN: not %clang_cc1 -std=c++26 -fcontracts -include-pch off.pch -fsyntax-only use-pch.cpp 2>&1 | FileCheck --check-prefix=OFF-ON use-pch.cpp

// Contracts change the keywords and the AST, so a module interface or a
// PCH built with contracts enabled cannot be used by a compilation with
// them disabled, nor the reverse; the mismatch is diagnosed.
// A mismatch of the evaluation
// semantic alone is accepted (pch-contract-semantic.cpp).

//--- on.cppm
export module M;
export int f(int x) pre(x > 0) { return x; }

//--- off.cppm
export module M;
export int f(int x) { return x; }

//--- use.cpp
// ON-OFF: error: C++2c contracts was enabled in precompiled file '{{.*}}on.pcm' but is currently disabled
// OFF-ON: error: C++2c contracts was disabled in precompiled file '{{.*}}off.pcm' but is currently enabled
import M;
int use() { return f(1); }

//--- on.h
int f(int x) pre(x > 0);

//--- off.h
int f(int x);

//--- use-pch.cpp
// ON-OFF: error: C++2c contracts was enabled in precompiled file '{{.*}}on.pch' but is currently disabled
// OFF-ON: error: C++2c contracts was disabled in precompiled file '{{.*}}off.pch' but is currently enabled
int use() { return f(1); }
