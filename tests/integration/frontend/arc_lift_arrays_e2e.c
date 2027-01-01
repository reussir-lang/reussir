//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for arc_lift_arrays_e2e.rr: prints the result of each test function.

#include <stdint.h>
#include <stdio.h>

extern int64_t test_element_ffi(void);
extern int64_t test_all_elements_ffi(void);
extern int64_t test_tree_ffi(void);
extern int64_t test_dynamic_ffi(void);
extern int64_t test_outlive_ffi(void);
extern int64_t test_write_shared_ffi(void);
extern int64_t test_write_unique_ffi(void);
extern int64_t test_shared_element_ffi(void);
extern int64_t test_move_ffi(void);

int main(void) {
  printf("element = %lld\n", (long long)test_element_ffi());
  printf("all elements = %lld\n", (long long)test_all_elements_ffi());
  printf("tree = %lld\n", (long long)test_tree_ffi());
  printf("dynamic = %lld\n", (long long)test_dynamic_ffi());
  printf("outlive = %lld\n", (long long)test_outlive_ffi());
  printf("write shared = %lld\n", (long long)test_write_shared_ffi());
  printf("write unique = %lld\n", (long long)test_write_unique_ffi());
  printf("shared element = %lld\n", (long long)test_shared_element_ffi());
  printf("move = %lld\n", (long long)test_move_ffi());
  return 0;
}
