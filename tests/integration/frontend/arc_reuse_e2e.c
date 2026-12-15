//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for arc_reuse_e2e.rr: the count is the `u32` at offset 0 of the box.

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

extern void *make_ffi(void);
extern void *bump_ffi(void *);
extern int64_t take_ffi(void *);

int main(void) {
  // Read the count after each step: after a box with a count of 0, the next
  // `bump` takes the shared path and gives a fresh box with a count of 1.
  void *first = make_ffi();
  void *second = bump_ffi(first);
  uint32_t second_count = *(uint32_t *)second;
  void *third = bump_ffi(second);
  uint32_t third_count = *(uint32_t *)third;
  int64_t value = take_ffi(third);
  if (second_count != 1 || third_count != 1 || value != 3) {
    fprintf(stderr, "counts %u %u, value %lld\n", second_count, third_count,
            (long long)value);
    return EXIT_FAILURE;
  }
  return EXIT_SUCCESS;
}
