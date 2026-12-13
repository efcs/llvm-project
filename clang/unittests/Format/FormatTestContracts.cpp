//===- unittest/Format/FormatTestContracts.cpp ----------------------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// clang-format support for C++ contract assertions (P2900): pre, post,
// contract_assert and their reserved __ spellings.
//
//===----------------------------------------------------------------------===//

#include "FormatTestBase.h"

#define DEBUG_TYPE "format-test-contracts"

namespace clang {
namespace format {
namespace test {
namespace {

class FormatTestContracts : public FormatTestBase {};

TEST_F(FormatTestContracts, Spacing) {
  verifyFormat("int g(int x) pre(x > 0) post(r: r > 0);",
               "int g(int x) pre (x>0) post (r : r>0);");
  verifyFormat("int f() post(r [[vendor::a]]: r > 0);");
  verifyFormat("int f(int x) pre [[vendor::attr]] (x > 0);");
  verifyFormat("void f() __pre(true) __post(r: r);");
  verifyFormat("void g() { contract_assert(x > 0); }");
  verifyFormat("void g() { __contract_assert(true); }");
  verifyFormat("int f(int *p) pre(p != nullptr && *p > 0);");
  verifyFormat("int f(int a, int b) pre(a * b > 0) pre(a & b);");

  auto Style = getLLVMStyle();
  Style.SpaceBeforeParens = FormatStyle::SBPO_Custom;
  Style.SpaceBeforeParensOptions.AfterContractKeywords = true;
  verifyFormat("int f(int x) pre (x > 0) post (r: r > x);", Style);
  verifyFormat("void g() { contract_assert (x > 0); }", Style);

  Style.SpaceBeforeParens = FormatStyle::SBPO_Always;
  Style.SpaceBeforeParensOptions = {};
  verifyFormat("int f (int x) pre (x > 0);", Style);
}

TEST_F(FormatTestContracts, SpecifierSequenceBreaking) {
  // Fits: stays on the declarator's line.
  verifyFormat("int f(int x) pre(x > 0) post(r: r > x);");
  // Does not fit: one per line, all at the continuation indent (F2).
  verifyFormat(
      "int very_long_function_name_here(int argument_one, int argument_two)\n"
      "    pre(argument_one > 0)\n"
      "    pre(argument_two > 0)\n"
      "    post(result: result > argument_one + argument_two);");
  verifyFormat("struct S {\n"
               "  void m(int a, int b) const noexcept\n"
               "      pre(a < b)\n"
               "      pre(a >= 0 && b < 100 && some_long_function_name(a, b))\n"
               "      post(r: r != 0);\n"
               "};");
  verifyFormat("int f(int argument_one, int argument_two)\n"
               "    pre(argument_one > 0 && argument_two > 0)\n"
               "    post(result: result > argument_one) {\n"
               "  return argument_one;\n"
               "}");
  // A single specifier that does not fit goes on its own line too.
  verifyFormat(
      "int very_long_function_name_here(int argument_one, int argument_two)\n"
      "    pre(argument_one > 0);");

  // Always (F3).
  auto Style = getLLVMStyle();
  Style.BreakBeforeContractSpecifiers = FormatStyle::BBCSS_Always;
  verifyFormat("int f(int x)\n"
               "    pre(x > 0)\n"
               "    post(r: r > x);",
               Style);
  verifyFormat("int f(int x)\n"
               "    pre(x > 0) {\n"
               "  return x;\n"
               "}",
               Style);
}

TEST_F(FormatTestContracts, LongPredicate) {
  // F4: the predicate wraps as a call's arguments do.
  verifyFormat("int f(int a, int b)\n"
               "    pre(a >= 0 && b < 100 && some_long_function_name(a, b) &&\n"
               "        another_condition(a))\n"
               "    post(r: r != 0);");
  verifyFormat(
      "void q(int x) {\n"
      "  contract_assert(x > 0 && some_really_long_function_name(x, x, x) &&\n"
      "                  another_really_long_name(x));\n"
      "}");

  // The block-indent layout (formerly AlignAfterOpenBracket: BlockIndent).
  auto Style = getLLVMStyle();
  Style.BreakAfterOpenBracketFunction = true;
  Style.BreakBeforeCloseBracketFunction = true;
  // As for a call `foo(...)`, breaking after `pre(` would save no columns
  // under a continuation indent of 4, so the predicate does not break there.
  verifyFormat("int f(int a, int b)\n"
               "    pre(a >= 0 && b < 100 && some_long_function_name(a, b) &&\n"
               "        another_condition(a))\n"
               "    post(r: r != 0);",
               Style);
  verifyFormat("void q(int x) {\n"
               "  contract_assert(\n"
               "      x > 0 && some_really_long_function_name(x, x, x) &&\n"
               "      another_really_long_name(x)\n"
               "  );\n"
               "}",
               Style);
}

TEST_F(FormatTestContracts, SpecifierSequenceEdgeCases) {
  // No column limit: WhenBroken never forces a break; Always still does.
  verifyFormat("int f(int x) pre(x > 0) post(r: r > x);", getWebKitStyle());
  auto Style = getLLVMStyle();
  Style.ColumnLimit = 0;
  verifyFormat("int f(int x) pre(x > 0) post(r: r > x);", Style);
  verifyFormat("int very_long_function_name_here(int argument_one, "
               "int argument_two) pre(argument_one > 0) post(r: r > 0);",
               Style);
  // Without a column limit, a sequence broken by hand stays broken.
  verifyNoChange("int f(int x)\n"
                 "    pre(x > 0)\n"
                 "    post(r: r > x);",
                 Style);
  Style.BreakBeforeContractSpecifiers = FormatStyle::BBCSS_Always;
  verifyFormat("int f(int x)\n"
               "    pre(x > 0)\n"
               "    post(r: r > x);",
               Style);

  // A sequence that fits is not broken to make room for something else; the
  // predicate wraps as a call's arguments at the same column would.
  verifyFormat("int g(int a) pre(a >\n"
               "                 0); // a trailing comment that is long enough "
               "to overflow 80");

  // Only this declarator's sequence counts, not the next declarator's.
  verifyFormat("int f(int x) pre(x > 0), g(int y) pre(y > 0);");
  verifyFormat("int f(int x) pre(x > 0), gggggggggggggggggg(int yyyyyyyyyyyy)\n"
               "                             pre(yyyyyyyyyyyy > 0);");

  // The first lambda's sequence breaks; the second's still fits.
  verifyFormat(
      "foo([](int a)\n"
      "        pre(a > 0 && some_really_long_condition_name(a, a, a) &&\n"
      "            other(a)) { return a; },\n"
      "    [](int b) pre(b > 0) post(r: r > 0) { return b; });");
}

TEST_F(FormatTestContracts, UnchangedNeighbours) {
  verifyFormat(
      "struct S {\n"
      "  S(int a) pre(a > 0) : m(a) {}\n"
      "  virtual int f(int a) const override pre(a > 0) post(r: r > 0) "
      "= 0;\n"
      "  int g() pre(true) = delete;\n"
      "  ~S() post(m == 0) = default;\n"
      "  int m;\n"
      "};");
  verifyFormat("auto tr(int x) -> int pre(x > 0) post(r: r > 0);");
  verifyFormat("template <class T>\n"
               "  requires C<T>\n"
               "T h(T t) pre(t.valid()) {\n"
               "  return t;\n"
               "}");
  verifyFormat("auto l = [](int x) pre(x > 0) { return x; };");
  verifyFormat("int ff(int x) pre(x > 0 && [&] { return x < 10; }()) "
               "post(r: r > 0) {\n"
               "  return x;\n"
               "}");

  auto Style = getLLVMStyle();
  Style.BreakBeforeBraces = FormatStyle::BS_Allman;
  Style.AllowShortFunctionsOnASingleLine = FormatStyle::ShortFunctionStyle();
  verifyFormat("int f(int x) pre(x > 0) post(r: r > x)\n"
               "{\n"
               "  return x;\n"
               "}",
               Style);
}

TEST_F(FormatTestContracts, LineComments) {
  // A line comment forces a break, so the sequence breaks as a unit.
  verifyFormat("int f(int x)\n"
               "    pre(x > 0) // why\n"
               "    post(r: r > x);",
               "int f(int x) pre(x > 0) // why\n"
               "    post(r: r > x);");

  // With no column limit the input's breaks are kept.
  auto Style = getLLVMStyle();
  Style.ColumnLimit = 0;
  verifyNoChange("int f(int x) pre(x > 0) // why\n"
                 "    post(r: r > x);",
                 Style);
}

TEST_F(FormatTestContracts, KeywordsAsNames) {
  verifyFormat("int pre = 1;\n"
               "int post(int);");
  verifyFormat("int &pre(int);\n"
               "int const post(int);");
  verifyFormat("void g() {\n"
               "  pre(1);\n"
               "  x = pre(1) + post(2);\n"
               "  a.pre(1);\n"
               "  if (x)\n"
               "    pre(y);\n"
               "}");
  // Not after a declarator's ')': casts, placement new, typeof, throw.
  verifyFormat("void g() {\n"
               "  x = (int)post(y);\n"
               "  std::cout << (int)post(x);\n"
               "  auto *p = new (buf) post(1);\n"
               "  throw (E)post(x);\n"
               "  ok &= v(a) && pre(b);\n"
               "  typeof(x) post(y);\n"
               "}");
  verifyFormat("T g() { co_return (T) pre(x); }");
}

TEST_F(FormatTestContracts, ConditionalCompilation) {
  // Standard: Auto still means C++26 in the passes for #if alternatives.
  verifyFormat("#if A\n"
               "int f(int x) post(r: r > 0);\n"
               "#else\n"
               "int g(int x) post(r: r > 0);\n"
               "#endif",
               getGoogleStyle(FormatStyle::LK_Cpp));
  verifyFormat("#if A\n"
               "int f(int x) post(r: r > 0);\n"
               "#else\n"
               "int g(int x) post(r: r > 0);\n"
               "#endif",
               getChromiumStyle(FormatStyle::LK_Cpp));
}

TEST_F(FormatTestContracts, BeforeCpp26) {
  // F8: an explicit older standard leaves the words alone, as it leaves
  // `requires` alone before C++20.
  auto Style = getLLVMStyle();
  Style.Standard = FormatStyle::LS_Cpp20;
  verifyFormat("int g(int x) pre(x > 0) post(r : r > 0);", Style);
}

} // namespace
} // namespace test
} // namespace format
} // namespace clang
