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
  void *first = make_ffi();
  void *second = bump_ffi(first);
  void *third = bump_ffi(second);
  uint32_t count = *(uint32_t *)third;
  int64_t value = take_ffi(third);
  if (count != 1 || value != 3) {
    fprintf(stderr, "count %u, value %lld\n", count, (long long)value);
    return EXIT_FAILURE;
  }
  return EXIT_SUCCESS;
}
