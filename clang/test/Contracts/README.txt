Tests for C++26 contracts (P2900).
Layout
  *.cpp, *.c   Compile-only tests (-verify, FileCheck on IR or AST), and
               tests that link and run (older ones; new ones go in Runnable/).
  Runnable/    Every test builds a program and runs it.  The directory is
               unsupported unless the libc++ and contracts runtime built with
               this compiler are present and the target runs natively
               (Runnable/lit.local.cfg).
  Sema/        Semantic-analysis tests; those named for a section of the
               working draft (decl.contract.func.cpp) check its examples.
  OpenBugs/    Watch tests for open defects, each marked XFAIL: * until
               the defect is fixed.  lit marks a whole file XFAIL, so a
               control belongs in a passing file next to the watch test
               (for example this-in-member-declaration-controls.cpp),
               never inside it.

Substitutions (lit.local.cfg)
  %libcxx_flags   -stdlib=libc++ plus -L and -rpath for the runtimes directory
                  of this build (lib/<target triple>), which holds libc++,
                  libc++abi (the contracts runtime of a C++ program) and
                  libcontracts (that of a C program).  A test that uses it
                  outside Runnable/ says `REQUIRES: contracts-libcxx` (a C
                  test, `contracts-libcontracts`), and `native` as well if it runs
                  what it built; both lines sit at the end of the file so that
                  they do not move the line numbers other checks rely on.
  %libcxx_libdir  That directory alone.

Generated files
  matrix-*.cpp are generated from a cross-product specification of contract
  features (each construct under each evaluation semantic); keep them uniform
  rather than editing one cell by hand.  They are the only tests here that pass
  -verify-ignore-unexpected=note.

Conventions
  * Pin the evaluation semantic on the RUN line
    (-fcontract-evaluation-semantic=...) when the test depends on it.
  * A run test that expects termination checks that its handler ran (a marker
    on stderr, matched by FileCheck), so that some other trap cannot pass it.
  * A run test reports a failed check with __builtin_abort() (or a non-zero
    exit), never assert(): -DNDEBUG removes it, and the assert integration
    turns it into a contract assertion whose semantic and handler the test
    may be changing.
  * A test says in a comment what it checks and why, citing the working
    draft section ([dcl.contract.func]) or the paper (P2900) it pins.
