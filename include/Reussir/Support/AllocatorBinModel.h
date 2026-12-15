//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
///
/// \file
/// This file defines the allocator size-class models.
///
//===----------------------------------------------------------------------===//

#pragma once

#ifndef REUSSIR_SUPPORT_ALLOCATORBINMODEL_H
#define REUSSIR_SUPPORT_ALLOCATORBINMODEL_H

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <optional>

#include <llvm/Support/MathExtras.h>

namespace reussir {

// Token reuse uses these models only to rank donors. The runtime always
// checks the actual block when it executes token.realloc.
enum class AllocatorBinModel : std::uint8_t { Mimalloc, Snmalloc };

inline constexpr std::size_t kAllocatorBinModelMax = 64UZ * 1024;

// mi_malloc_small requires a natural alignment and a size of at most
// 128 words. Keep this 64-bit limit independent of the pairing model.
inline constexpr std::size_t kSmallAllocationLimit = 1024;

constexpr std::optional<std::size_t>
allocatorBinSize(AllocatorBinModel model, std::size_t align, std::size_t size) {
  if (!std::has_single_bit(align) || align > kAllocatorBinModelMax ||
      size == 0 || size > kAllocatorBinModelMax)
    return std::nullopt;

  switch (model) {
  case AllocatorBinModel::Mimalloc:
    // Only the plain mi_malloc path has predictable bins.
    if (align > 8 || size % align != 0)
      return std::nullopt;
    break;
  case AllocatorBinModel::Snmalloc:
    // sn_rust_alloc rounds the request before classification. The minimum
    // block holds two pointers on the 64-bit heap.
    size = std::max<std::size_t>(16, llvm::alignTo(size, align));
    break;
  }

  // Both tuned builds use 8-byte steps through 64 bytes. Each subsequent
  // power-of-two interval contains four bins.
  const auto step = std::max<std::size_t>(8, std::bit_ceil(size) / 8);
  return llvm::alignTo(size, step);
}

struct AllocationLayout {
  std::size_t align;
  std::size_t size;
};

constexpr bool sameAllocatorBin(AllocatorBinModel model, AllocationLayout donor,
                                AllocationLayout recipient) {
  if (donor.align != recipient.align)
    return false;
  const auto bin = allocatorBinSize(model, donor.align, donor.size);
  // realloc_dead moves a block when the new size is less than half its size.
  return bin && recipient.size >= *bin / 2 &&
         bin == allocatorBinSize(model, recipient.align, recipient.size);
}

} // namespace reussir

#endif // REUSSIR_SUPPORT_ALLOCATORBINMODEL_H
