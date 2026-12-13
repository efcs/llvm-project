// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s

// A result name needs a non-void return type ([dcl.contract.res]):
// constructors and destructors have none.  Any other return type is fine --
// pointers, references, pointers to members and to functions, and
// address-space-qualified pointers -- and the result name has that type.

struct Structors {
  Structors() post(result : true);
  // expected-error@-1 {{result name 'result' cannot appear in a postcondition for a function with a void return type}}
  ~Structors() post(result : true);
  // expected-error@-1 {{result name 'result' cannot appear in a postcondition for a function with a void return type}}
  Structors(int) post(true);
};

struct PointerResult { int value; };

PointerResult *pointer_result()
    post(result : result != nullptr && result->value >= 0);
const PointerResult *const_pointer_result()
    post(result : result != nullptr && result->value >= 0);
PointerResult **pointer_pointer_result()
    post(result : result != nullptr && *result != nullptr);
PointerResult &reference_result() post(result : result.value >= 0);
PointerResult *&reference_to_pointer_result()
    post(result : result != nullptr && result->value >= 0);
int PointerResult::*member_pointer_result() post(result : result != nullptr);
int (*function_pointer_result())() post(result : result() == 0);

// The result name keeps the address space of the returned pointer: the
// deleted overload without it is not chosen.
bool accepts_address_space_pointer(
    int *__attribute__((address_space(1))) const &);
bool accepts_address_space_pointer(int *const &) = delete;
int *__attribute__((address_space(1))) attributed_pointer_result()
    post(result : accepts_address_space_pointer(result));

void &invalid_reference_result() post(result : true);
// expected-error@-1 {{cannot form a reference to 'void'}}
// expected-error@-2 {{'post' cannot appear on an invalid declaration}}
