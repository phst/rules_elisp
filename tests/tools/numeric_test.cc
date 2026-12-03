// Copyright 2025, 2026 Philipp Stephani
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

#include "elisp/private/tools/numeric.h"

#include <cstdint>
#include <limits>
#include <optional>

#include "gmock/gmock.h"
#include "gtest/gtest.h"

namespace rules_elisp {
namespace {

using ::testing::Optional;

TEST(InRangeTest, ChecksRange) {
  EXPECT_TRUE(InRange<int>(0));
  EXPECT_TRUE(InRange<int>(0u));
  EXPECT_TRUE(InRange<int>(0l));
  EXPECT_TRUE(InRange<int>(0ul));
  EXPECT_TRUE(InRange<int>(std::numeric_limits<int>::min()));
  EXPECT_TRUE(InRange<int>(std::numeric_limits<int>::max()));
  EXPECT_TRUE(InRange<int>(std::numeric_limits<unsigned int>::min()));
  EXPECT_FALSE(InRange<int>(std::numeric_limits<unsigned int>::max()));

  EXPECT_TRUE(InRange<unsigned int>(0));
  EXPECT_TRUE(InRange<unsigned int>(0u));
  EXPECT_TRUE(InRange<unsigned int>(0l));
  EXPECT_TRUE(InRange<unsigned int>(0ul));
  EXPECT_FALSE(InRange<unsigned int>(-1));
  EXPECT_TRUE(InRange<unsigned int>(std::numeric_limits<unsigned int>::min()));
  EXPECT_TRUE(InRange<unsigned int>(std::numeric_limits<unsigned int>::max()));
  EXPECT_FALSE(InRange<unsigned int>(std::numeric_limits<int>::min()));
  EXPECT_TRUE(InRange<unsigned int>(std::numeric_limits<int>::max()));

  EXPECT_TRUE(InRange<std::int8_t>(0));
  EXPECT_TRUE(InRange<std::int8_t>(0u));
  EXPECT_TRUE(InRange<std::int8_t>(0l));
  EXPECT_TRUE(InRange<std::int8_t>(0ul));
  EXPECT_TRUE(InRange<std::int8_t>(-128));
  EXPECT_FALSE(InRange<std::int8_t>(-129));
  EXPECT_TRUE(InRange<std::int8_t>(127));
  EXPECT_FALSE(InRange<std::int8_t>(128));

  EXPECT_TRUE(InRange<std::uint8_t>(0));
  EXPECT_TRUE(InRange<std::uint8_t>(0u));
  EXPECT_TRUE(InRange<std::uint8_t>(0l));
  EXPECT_TRUE(InRange<std::uint8_t>(0ul));
  EXPECT_FALSE(InRange<std::uint8_t>(-1));
  EXPECT_TRUE(InRange<std::uint8_t>(255));
  EXPECT_FALSE(InRange<std::uint8_t>(256));
}

TEST(CastNumberTest, ReturnsValueIfInRange) {
  EXPECT_THAT(CastNumber<unsigned int>(0), Optional(0u));
}

TEST(CastNumberTest, ReturnsNulloptIfOutOfRange) {
  EXPECT_EQ(CastNumber<unsigned int>(-1), std::nullopt);
}

TEST(MultiplyTest, WorksIfExact) {
  EXPECT_THAT(Multiply<unsigned int>(0u, 0u), Optional(0u));
  EXPECT_THAT(Multiply<unsigned int>(1000u, 0u), Optional(0u));
  EXPECT_THAT(Multiply<unsigned int>(0u, 1000u), Optional(0u));
  EXPECT_THAT(Multiply<unsigned int>(2u, 2u), Optional(4u));
}

TEST(MultiplyTest, ReturnsNullOnOverflow) {
  EXPECT_EQ(Multiply<std::uint8_t>(1000u, 1u), std::nullopt);
  EXPECT_EQ(Multiply<std::uint8_t>(50u, 30u), std::nullopt);
}

TEST(ClampTest, ClampsFromSmallToLarge) {
  EXPECT_EQ((Clamp<std::int64_t, 1, 7>(std::int32_t{0})), 1);
  EXPECT_EQ((Clamp<std::int64_t, 1, 7>(std::int32_t{1})), 1);
  EXPECT_EQ((Clamp<std::int64_t, 1, 7>(std::int32_t{7})), 7);
  EXPECT_EQ((Clamp<std::int64_t, 1, 7>(std::int32_t{10})), 7);

  EXPECT_EQ((Clamp<std::int64_t, -128, 0>(std::int8_t{-128})), -128);
  EXPECT_EQ((Clamp<std::int64_t, 0, 127>(std::int8_t{127})), 127);
}

TEST(ClampTest, ClampsFromLargeToSmall) {
  EXPECT_EQ((Clamp<std::int8_t, -128, 127>(std::int32_t{-1000})), -128);
  EXPECT_EQ((Clamp<std::int8_t, -128, 127>(std::int32_t{1000})), 127);
}

TEST(ClampTest, ClampsFromSignedToUnsigned) {
  EXPECT_EQ((Clamp<std::uint8_t, 0, 2>(std::int16_t{-10})), 0);
  EXPECT_EQ((Clamp<std::uint8_t, 100, 255>(std::int32_t{255})), 255);
}

}  // namespace
}  // namespace rules_elisp
