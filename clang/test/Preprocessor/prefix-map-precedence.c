// UNSUPPORTED: system-windows, system-cygwin
// RUN: %clang -E -P -fmacro-prefix-map==MACRO/ -ffile-prefix-map==FILE/ %s \
// RUN:   | FileCheck %s --check-prefix=MACRO-FIRST
// RUN: %clang -E -P -ffile-prefix-map==FILE/ -fmacro-prefix-map==MACRO/ %s \
// RUN:   | FileCheck %s --check-prefix=FILE-FIRST
// RUN: %clang -E -P -fmacro-prefix-map==FIRST/ -fmacro-prefix-map==SECOND/ %s \
// RUN:   | FileCheck %s --check-prefix=TWO-MACRO
// RUN: %clang -E -P -fmacro-prefix-map==SHORT/ -fmacro-prefix-map=././=LONG/ %s \
// RUN:   | FileCheck %s --check-prefix=GREATEST
// RUN: %clang -E -P -fmacro-prefix-map=././=LONG/ -ffile-prefix-map==SHORT/ %s \
// RUN:   | FileCheck %s --check-prefix=GREATEST
// RUN: %clang -E -P -fmacro-prefix-map=./=/mapped %s \
// RUN:   | FileCheck %s --check-prefix=AS-WRITTEN
// RUN: not %clang -E -P -fcanon-prefix-map -fmacro-prefix-map=./=/mapped %s 2>&1 \
// RUN:   | FileCheck %s --check-prefix=CANON

// Clang's __FILE__ prefix maps, pinned where they differ from GCC's.
//
// -ffile-prefix-map= and -fmacro-prefix-map= go into one map keyed by the
// old prefix and tried greatest key first, so for an equal old prefix the
// last option given wins, whichever it is (g++ also lets the last of one
// kind win, but tries every -ffile-prefix-map= before any
// -fmacro-prefix-map=, so it gives FILE-FIRST "FILE/").  The old prefix is
// compared with the name as written:
// "./" matches the first two characters of "././x.c", and only the result
// has its "./" components removed.  There is no -fcanon-prefix-map.

FILE: __FILE__
#line 100 "././x.c"
LINE: __FILE__

// MACRO-FIRST: FILE: "FILE/{{.*}}prefix-map-precedence.c"
// MACRO-FIRST: LINE: "FILE/x.c"

// FILE-FIRST: FILE: "MACRO/{{.*}}prefix-map-precedence.c"
// FILE-FIRST: LINE: "MACRO/x.c"

// TWO-MACRO: FILE: "SECOND/{{.*}}prefix-map-precedence.c"
// TWO-MACRO: LINE: "SECOND/x.c"

// GREATEST: LINE: "LONG/x.c"

// AS-WRITTEN: LINE: "/mapped./x.c"

// CANON: error: unknown argument: '-fcanon-prefix-map'
