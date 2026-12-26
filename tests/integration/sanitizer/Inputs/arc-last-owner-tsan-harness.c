// Driver for arc-last-owner-tsan.rr: each round gives one reference to one
// root to each of four new threads. All references are released by the
// threads, so one of them is the last owner. The join of each round gives
// the sanitizer the order between rounds.
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>

#define THREADS 4
#define ROUNDS 1000

struct pair {
  void *keep;
  void *extra;
};

extern void *make_ffi(void);
extern void dup_ffi(struct pair *out, void **in);
extern int64_t work_ffi(void *root);

struct job {
  void *root;
  int64_t sum;
  pthread_barrier_t *start;
};

static void *run(void *raw) {
  struct job *job = raw;
  pthread_barrier_wait(job->start);
  // work_ffi consumes the thread's reference.
  job->sum = work_ffi(job->root);
  return NULL;
}

int main(void) {
  int64_t total = 0;
  for (int round = 0; round < ROUNDS; ++round) {
    struct job jobs[THREADS];
    pthread_t threads[THREADS];
    pthread_barrier_t start;
    pthread_barrier_init(&start, NULL, THREADS);
    void *root = make_ffi();
    for (int i = 0; i + 1 < THREADS; ++i) {
      struct pair split;
      dup_ffi(&split, &root);
      root = split.keep;
      jobs[i].root = split.extra;
    }
    jobs[THREADS - 1].root = root;
    for (int i = 0; i < THREADS; ++i) {
      jobs[i].start = &start;
      pthread_create(&threads[i], NULL, run, &jobs[i]);
    }
    for (int i = 0; i < THREADS; ++i) {
      pthread_join(threads[i], NULL);
      total += jobs[i].sum;
    }
    pthread_barrier_destroy(&start);
  }
  printf("total = %lld\n", (long long)total);
  return 0;
}
