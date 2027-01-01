//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for arc_lift_parallel.rr: THREADS workers share one `Arc<Config>`.
// `worker_ffi` takes its two scalar arguments directly; `dup_ffi` returns its
// struct through a leading pointer and takes its argument through a pointer to
// a packed argument struct, as in arc_boxes_parallel.c.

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
extern int64_t finish_ffi(void *config);

enum { THREADS = 4, STEPS = 2000, STEP_SUM = 1 + 2 + 3 + 7 + 4 + 5 + 6 };

int main(void) {
  void *config = make_ffi();
  void *handles[THREADS];
  for (int i = 0; i < THREADS; ++i) {
    struct dup_arg in = {config};
    struct pair out;
    dup_ffi(&out, &in);
    handles[i] = out.extra;
    config = out.keep;
  }

  int64_t sum = 0;
  omp_set_num_threads(THREADS);
#pragma omp parallel reduction(+ : sum)
  {
    sum += worker_ffi(handles[omp_get_thread_num()], STEPS);
  }

  // The last step consumes the last reference.
  int64_t last = finish_ffi(config);
  int64_t want = (int64_t)THREADS * STEPS * STEP_SUM;
  if (sum != want || last != STEP_SUM) {
    fprintf(stderr, "sum %lld, want %lld, last %lld\n", (long long)sum,
            (long long)want, (long long)last);
    return EXIT_FAILURE;
  }
  printf("shared Arc<Config>: %lld\n", (long long)sum);
  return EXIT_SUCCESS;
}
