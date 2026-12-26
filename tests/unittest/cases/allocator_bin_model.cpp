//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//

#include "Reussir/Support/AllocatorBinModel.h"

#include <gtest/gtest.h>

namespace reussir {
namespace {
using enum AllocatorBinModel;

TEST(AllocatorBinModelTest, MinimumAndAlignment) {
  EXPECT_FALSE(sameAllocatorBin(Mimalloc, {8, 8}, {8, 16}));
  EXPECT_TRUE(sameAllocatorBin(Snmalloc, {8, 8}, {8, 16}));
  EXPECT_FALSE(sameAllocatorBin(Snmalloc, {1, 16}, {1, 7}));
  EXPECT_FALSE(sameAllocatorBin(Mimalloc, {16, 24}, {16, 32}));
  EXPECT_TRUE(sameAllocatorBin(Snmalloc, {16, 24}, {16, 32}));
  EXPECT_FALSE(sameAllocatorBin(Mimalloc, {8, 17}, {8, 24}));
  EXPECT_TRUE(sameAllocatorBin(Snmalloc, {8, 17}, {8, 24}));
}

TEST(AllocatorBinModelTest, ClassBoundaries) {
  for (auto model : {Mimalloc, Snmalloc}) {
    EXPECT_FALSE(sameAllocatorBin(model, {8, 24}, {8, 32}));
    EXPECT_FALSE(sameAllocatorBin(model, {8, 64}, {8, 72}));
    EXPECT_TRUE(sameAllocatorBin(model, {8, 72}, {8, 80}));
    EXPECT_TRUE(sameAllocatorBin(model, {8, 65528}, {8, 65536}));
    EXPECT_FALSE(sameAllocatorBin(model, {8, 65544}, {8, 65552}));
    EXPECT_FALSE(sameAllocatorBin(model, {8, 72}, {4, 80}));
  }
}

} // namespace
} // namespace reussir
