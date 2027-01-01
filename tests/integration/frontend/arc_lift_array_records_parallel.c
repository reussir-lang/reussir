//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for arc_lift_array_records_parallel.rr: THREADS workers share one
// `Arc<Config>`. `worker_ffi` takes its two scalar arguments directly;
// `dup_ffi` returns its struct through a leading pointer and takes its
// argument through a pointer to a packed argument struct, as in
// arc_boxes_parallel.c.

#include <omp.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

struct dup_arg {
  void *config;
};
struct pair {
  void *keep;
  void *extra;
};

extern void *make_ffi(void);
extern void dup_ffi(struct pair *out, struct dup_arg *in);
extern int64_t worker_ffi(void *config, int64_t steps);

enum { THREADS = 4, STEPS = 2000 };

int main(void) {
  // The main thread keeps no reference: the last worker gets the original.
  void *config = make_ffi();
  void *handles[THREADS];
  for (int i = 0; i + 1 < THREADS; ++i) {
    struct dup_arg in = {config};
    struct pair out;
    dup_ffi(&out, &in);
    handles[i] = out.extra;
    config = out.keep;
  }
  handles[THREADS - 1] = config;

  int64_t sum = 0;
  omp_set_num_threads(THREADS);
#pragma omp parallel reduction(+ : sum)
  {
    sum += worker_ffi(handles[omp_get_thread_num()], STEPS);
  }

  // One step gives 28 + 109. The last read of a worker gives 10.
  int64_t want = (int64_t)THREADS * (137 * (int64_t)STEPS + 10);
  if (sum != want) {
    fprintf(stderr, "sum %lld, want %lld\n", (long long)sum, (long long)want);
    return EXIT_FAILURE;
  }
  printf("shared Arc arrays: %lld\n", (long long)sum);
  return EXIT_SUCCESS;
}
