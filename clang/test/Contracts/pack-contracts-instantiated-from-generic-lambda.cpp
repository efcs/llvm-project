// RUN: %clang_cc1 -std=c++26 -fcontracts -fsyntax-only -verify %s
// expected-no-diagnostics

// Function templates with parameter packs whose postcondition (or fold
// expression over the pack in a pre- or postcondition) is on the first
// declaration and whose definition omits it, instantiated from a dependent
// context, from a lambda and from a generic lambda.

struct Result {
  int *get() const;
  int use_count() const;
};

template <class T, class... Args>
Result make_result(Args &&...args)
  post(result: result.get() != nullptr && result.use_count() == 1);

template <class T, class... Args>
Result make_result(Args &&...args) {
  return {};
}

template <class... Args>
int sum(const int initial, const Args... args)
  pre(((args >= 0) && ...))
  post(result: result >= initial) {
  return initial + (args + ... + 0);
}

template <class... Args>
int const_ref_sum(const Args &...args)
  post(result: result >= (args + ... + 0)) {
  return (args + ... + 0);
}

template <class Callback>
void instantiate_from_dependent_context(Callback &&callback) {
  callback(make_result<int>());
  callback(make_result<int>(1, 2, 3));
  callback(sum(1));
  callback(sum(1, 2, 3));
  callback(const_ref_sum(1, 2, 3));
}

template <class T, class... Args>
Result make_result_in_lambda(Args &&...args)
  post(result: result.get() != nullptr && result.use_count() == 1) {
  return {};
}

template <class T, class... Args>
Result make_result_in_generic_lambda(Args &&...args)
  post(result: result.get() != nullptr && result.use_count() == 1) {
  return {};
}

template <class Callback>
using callback_result_t = decltype(((Callback *)nullptr)->operator()(0));

template <class Callback>
void inspect_callback(Callback) {
  using result_type = callback_result_t<Callback>;
}

template <class T>
struct PartiallyInstantiatedPack {
  template <class... Args>
  static int positive_sum(const Args... args)
    pre(((args > 0) && ...))
    post(result: result > 0) {
    return (args + ... + 0);
  }
};

template struct PartiallyInstantiatedPack<int>;

void use() {
  instantiate_from_dependent_context([](auto) {});

  [] {
    auto result = make_result_in_lambda<int>();
    (void)result;
  }();

  inspect_callback([](auto &&value) {
    return make_result_in_generic_lambda<int>((decltype(value) &&)value);
  });

  (void)PartiallyInstantiatedPack<int>::positive_sum(1, 2, 3);
}
