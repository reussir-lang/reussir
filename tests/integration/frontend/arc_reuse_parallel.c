//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for arc_reuse_parallel.rr: THREADS workers share each `Arc` closure
// job, as in arc_boxes_parallel.c. With an argument N, only job N runs.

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

extern void *make_slots_ffi(void);
extern void *make_bump_ffi(void);
extern void *make_dynamic_ffi(void);
extern void dup_ffi(struct pair *out, struct dup_arg *in);
extern int64_t worker_ffi(void *job, int64_t steps);
extern int64_t finish_ffi(void *job);

enum { THREADS = 4, STEPS = 300 };

static int64_t slots_value(int64_t n) { return 1 + n + 31 + n + 1; }
static int64_t bump_value(int64_t n) { return n + 2 + 12 + 40 + n + 1; }
static int64_t dynamic_value(int64_t n) { return 9 + 2 * n + 3 + 5 + n + 1; }

static int run(const char *name, void *(*make)(void),
               int64_t (*value)(int64_t)) {
  void *job = make();
  void *handles[THREADS];
  for (int i = 0; i < THREADS; ++i) {
    struct dup_arg in = {job};
    struct pair out;
    dup_ffi(&out, &in);
    handles[i] = out.extra;
    job = out.keep;
  }
  int64_t sum = 0;
#pragma omp parallel num_threads(THREADS) reduction(+ : sum)
  {
    sum += worker_ffi(handles[omp_get_thread_num()], STEPS);
  }
  int64_t want = 0;
  for (int64_t n = 1; n <= STEPS; ++n)
    want += THREADS * value(n);
  int64_t last = finish_ffi(job);
  if (sum != want || last != value(0)) {
    fprintf(stderr, "%s: sum %lld, want %lld, last %lld, want %lld\n", name,
            (long long)sum, (long long)want, (long long)last,
            (long long)value(0));
    return 1;
  }
  return 0;
}

int main(int argc, char **argv) {
  int only = argc > 1 ? atoi(argv[1]) : -1;
  int failed = 0;
  if (only < 0 || only == 0)
    failed |= run("slots", make_slots_ffi, slots_value);
  if (only < 0 || only == 1)
    failed |= run("bump", make_bump_ffi, bump_value);
  if (only < 0 || only == 2)
    failed |= run("dynamic", make_dynamic_ffi, dynamic_value);
  return failed ? EXIT_FAILURE : EXIT_SUCCESS;
}
