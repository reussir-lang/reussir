//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for arc_boxes_parallel.rr: THREADS workers share one `Arc` closure.
// `worker_ffi` takes its two scalar arguments directly; `dup_ffi` returns its
// struct through a leading pointer and takes its argument through a pointer to
// a packed argument struct, as in arc_bigint_parallel.c.

#include <omp.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

struct dup_arg {
  void *job;
};
struct pair {
  void *keep;
  void *extra;
};

extern void *make_job_ffi(void);
extern void dup_ffi(struct pair *out, struct dup_arg *in);
extern int64_t worker_ffi(void *job, int64_t steps);
extern int64_t finish_ffi(void *job);

enum { THREADS = 4, STEPS = 2000 };

int main(void) {
  void *job = make_job_ffi();
  void *handles[THREADS];
  for (int i = 0; i < THREADS; ++i) {
    struct dup_arg in = {job};
    struct pair out;
    dup_ffi(&out, &in);
    handles[i] = out.extra;
    job = out.keep;
  }

  int64_t sum = 0;
  omp_set_num_threads(THREADS);
#pragma omp parallel reduction(+ : sum)
  {
    sum += worker_ffi(handles[omp_get_thread_num()], STEPS);
  }

  // Each call gives 3 + n. The last call consumes the last reference.
  int64_t last = finish_ffi(job);
  int64_t want = (int64_t)THREADS * (3 * STEPS + (int64_t)STEPS * (STEPS + 1) / 2);
  if (sum != want || last != 3) {
    fprintf(stderr, "sum %lld, want %lld, last %lld\n", (long long)sum,
            (long long)want, (long long)last);
    return EXIT_FAILURE;
  }
  printf("shared Arc closure: %lld\n", (long long)sum);
  return EXIT_SUCCESS;
}
