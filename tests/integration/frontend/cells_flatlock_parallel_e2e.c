#include <omp.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

/* Trampoline ABI as in cells_sync_parallel_e2e.c: a struct result goes
   through a leading sret pointer, and several arguments go as one pointer
   to a packed argument struct. */
struct handle_arg {
  void *cell;
};
struct pair {
  void *keep;
  void *extra;
};
struct worker_args {
  void *map;
  void *counter;
  void *bounded;
  int64_t tid;
  int64_t stride;
  int64_t upto;
  uint64_t limit;
  int64_t rounds;
};

extern void *make_map_ffi(void);
extern void *make_counter_ffi(void);
extern void dup_map_ffi(struct pair *out, struct handle_arg *in);
extern void dup_counter_ffi(struct pair *out, struct handle_arg *in);
extern int64_t worker_ffi(struct worker_args *);
extern int64_t map_total_ffi(void *);
extern int64_t counter_value_ffi(void *);
/* The generated trampoline takes these two arguments directly. */
extern int64_t bounded_value_ffi(void *, uint64_t);

enum { MAX_THREADS = 256 };

/* Optional arguments: thread count, number of keys, combine limit of the
   bounded counter, and rounds of 1024 bounded bumps per thread. */
int main(int argc, char **argv) {
  int threads = argc > 1 ? atoi(argv[1]) : 8;
  int64_t keys = argc > 2 ? atoll(argv[2]) : 4000;
  uint64_t limit = argc > 3 ? strtoull(argv[3], NULL, 10) : 2;
  int64_t rounds = argc > 4 ? atoll(argv[4]) : 16;
  if (threads < 1 || threads > MAX_THREADS)
    return EXIT_FAILURE;

  void *map = make_map_ffi();
  void *counter = make_counter_ffi();
  void *bounded = make_counter_ffi();
  void *maps[MAX_THREADS];
  void *counters[MAX_THREADS];
  void *boundeds[MAX_THREADS];
  for (int i = 0; i < threads; ++i) {
    struct handle_arg in = {map};
    struct pair out;
    dup_map_ffi(&out, &in);
    maps[i] = out.extra;
    map = out.keep;
    in.cell = counter;
    dup_counter_ffi(&out, &in);
    counters[i] = out.extra;
    counter = out.keep;
    in.cell = bounded;
    dup_counter_ffi(&out, &in);
    boundeds[i] = out.extra;
    bounded = out.keep;
  }

  omp_set_dynamic(0);
  omp_set_num_threads(threads);
#pragma omp parallel
  {
    int tid = omp_get_thread_num();
    struct worker_args a = {maps[tid], counters[tid], boundeds[tid], tid,
                            threads,   keys,          limit,         rounds};
    worker_ffi(&a);
  }

  int64_t sum = map_total_ffi(map);
  int64_t count = counter_value_ffi(counter);
  int64_t bounded_count = bounded_value_ffi(bounded, limit);
  int64_t want = keys * (keys - 1) / 2;
  int64_t want_bounded = threads * rounds * 1024;
  if (sum != want || count != keys || bounded_count != want_bounded) {
    fprintf(stderr,
            "map total %lld (want %lld), count %lld (want %lld), bounded "
            "count %lld (want %lld)\n",
            (long long)sum, (long long)want, (long long)count,
            (long long)keys, (long long)bounded_count,
            (long long)want_bounded);
    return EXIT_FAILURE;
  }
  printf("flatlock parallel: %lld %lld %lld\n", (long long)sum,
         (long long)count, (long long)bounded_count);
  return EXIT_SUCCESS;
}
