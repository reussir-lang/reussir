//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for arc_lift_e2e.rr: prints the result of each test function.

#include <stdint.h>
#include <stdio.h>

extern int64_t test_field_ffi(void);
extern int64_t test_option_ffi(void);
extern int64_t test_list_ffi(void);
extern int64_t test_nullable_ffi(void);
extern int64_t test_nested_ffi(void);
extern int64_t test_pattern_ffi(void);
extern int64_t test_variant_ffi(void);
extern int64_t test_pinned_ffi(void);
extern int64_t test_outlive_ffi(void);
extern int64_t test_shared_member_ffi(void);
extern int64_t test_move_ffi(void);
extern int64_t test_read_all_ffi(void);

int main(void) {
  printf("field = %lld\n", (long long)test_field_ffi());
  printf("option = %lld\n", (long long)test_option_ffi());
  printf("list = %lld\n", (long long)test_list_ffi());
  printf("nullable = %lld\n", (long long)test_nullable_ffi());
  printf("nested = %lld\n", (long long)test_nested_ffi());
  printf("pattern = %lld\n", (long long)test_pattern_ffi());
  printf("variant = %lld\n", (long long)test_variant_ffi());
  printf("pinned = %lld\n", (long long)test_pinned_ffi());
  printf("outlive = %lld\n", (long long)test_outlive_ffi());
  printf("shared member = %lld\n", (long long)test_shared_member_ffi());
  printf("move = %lld\n", (long long)test_move_ffi());
  printf("read all = %lld\n", (long long)test_read_all_ffi());
  return 0;
}
