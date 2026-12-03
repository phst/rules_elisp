// Copyright 2020-2026 Google LLC
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

#ifndef ELISP_PRIVATE_TOOLS_NUMERIC_H_
#define ELISP_PRIVATE_TOOLS_NUMERIC_H_

#include <algorithm>
#include <limits>
#include <optional>
#include <type_traits>

#include "absl/meta/type_traits.h"

namespace rules_elisp {

template <typename R, typename T>
[[nodiscard]] constexpr bool InRange(const T n) {
  static_assert(std::is_integral_v<R>);
  static_assert(std::is_integral_v<T>);
  using RL = std::numeric_limits<R>;
  using TL = std::numeric_limits<T>;
  if constexpr (RL::is_signed == TL::is_signed) {
    return n >= RL::min() && n <= RL::max();
  }
  if constexpr (RL::is_signed && !TL::is_signed) {
    return n <= std::make_unsigned_t<R>{RL::max()};
  }
  if constexpr (!RL::is_signed && TL::is_signed) {
    return n >= 0 && static_cast<std::make_unsigned_t<T>>(n) <= RL::max();
  }
}

template <typename To, typename From>
std::optional<To> CastNumber(const From n) {
  return InRange<To>(n) ? static_cast<To>(n) : std::optional<To>();
}

template <typename T, typename A, typename B>
constexpr std::optional<T> Multiply(const A a, const B b) {
  static_assert(std::is_integral_v<T>);
  static_assert(std::is_unsigned_v<T>);
  static_assert(std::is_integral_v<A>);
  static_assert(std::is_unsigned_v<A>);
  static_assert(std::is_integral_v<B>);
  static_assert(std::is_unsigned_v<B>);
  if (a == 0 || b == 0) return T{0};
  using R = std::common_type_t<A, B>;
  static_assert(std::is_integral_v<R>);
  static_assert(std::is_unsigned_v<R>);
  const R r = a * b;
  return r / b == a ? CastNumber<T>(r) : std::nullopt;
}

template <typename T, T low, T high, typename F>
constexpr T Clamp(const F n) {
  static_assert(std::is_integral_v<T>);
  static_assert(std::is_integral_v<F>);
  static_assert(low <= high);
  static_assert(InRange<F>(low));
  static_assert(InRange<F>(high));
  return static_cast<T>(std::clamp(F{n}, F{low}, F{high}));
}

}  // namespace rules_elisp

#endif  // ELISP_PRIVATE_TOOLS_NUMERIC_H_
