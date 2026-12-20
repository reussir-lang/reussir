// Driver for the sanitizer legs of frontend/arc_member_retain.rr: each round
// gives one reference to one root to each of four new threads. Each thread
// moves its reference into one of the functions and then releases the two
// references that the function returns. One thread frees the root while the
// other threads retain its member. The join of each round gives the
// sanitizer the order between rounds.
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>

#define THREADS 4
#define ROUNDS 900

struct pair {
  void *first;
  void *second;
};

extern void *make_ffi(void);
extern void dup_ffi(struct pair *out, void **in);
extern void bound_once_ffi(struct pair *out, void **in);
extern void read_twice_ffi(struct pair *out, void **in);
extern void new_box_ffi(struct pair *out, void **in);
extern int64_t label_id_ffi(void *label);
extern int64_t wrap_id_ffi(void *wrap);

struct job {
  void *root;
  int kind;
  int64_t sum;
  pthread_barrier_t *start;
};

static void *run(void *raw) {
  struct job *job = raw;
  struct pair out;
  pthread_barrier_wait(job->start);
  switch (job->kind) {
  case 0:
    bound_once_ffi(&out, &job->root);
    job->sum = label_id_ffi(out.first) + label_id_ffi(out.second);
    break;
  case 1:
    read_twice_ffi(&out, &job->root);
    job->sum = label_id_ffi(out.first) + label_id_ffi(out.second);
    break;
  default:
    new_box_ffi(&out, &job->root);
    job->sum = wrap_id_ffi(out.first) + label_id_ffi(out.second);
    break;
  }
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
      root = split.first;
      jobs[i].root = split.second;
    }
    jobs[THREADS - 1].root = root;
    for (int i = 0; i < THREADS; ++i) {
      jobs[i].kind = (round + i) % 3;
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
