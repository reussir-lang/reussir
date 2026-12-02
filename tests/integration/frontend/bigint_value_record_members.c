//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for bigint_value_record_members.rr: each test returns 1 when its
// checks hold. The argument reaches the tests at run time, so their integers
// and records cannot fold to constants; 1 and 2 take both branches.

#include <stdio.h>
#include <stdlib.h>

extern unsigned long long test_record_loop_ffi(unsigned long long k);
extern unsigned long long test_tuple_loop_ffi(unsigned long long k);
extern unsigned long long test_shared_members_ffi(unsigned long long k);
extern unsigned long long test_mixed_ffi(unsigned long long k);

static void expect(const char *name, unsigned long long k,
                   unsigned long long got) {
  if (got != 1) {
    fprintf(stderr, "%s(%llu): got %llu, want 1\n", name, k, got);
    exit(1);
  }
}

int main(void) {
  for (unsigned long long k = 1; k <= 2; ++k) {
    expect("record_loop", k, test_record_loop_ffi(k));
    expect("tuple_loop", k, test_tuple_loop_ffi(k));
    expect("shared_members", k, test_shared_members_ffi(k));
    expect("mixed", k, test_mixed_ffi(k));
  }
  return 0;
}
