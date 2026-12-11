// Checks while_unique_state_e2e.rr against plain C models of the same loops.
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define DEMOS(X)                                                               \
  X(zero_trip)                                                                 \
  X(shared_init) X(field_init) X(captured_init) X(unchanged_member)            \
      X(swapped_members) X(same_box_twice) X(saved_then_updated)               \
          X(stored_in_cell) X(yields_field) X(call_in_body) X(nested_loops)    \
              X(loop_in_recursion) X(record_shared_init) X(arc_shared_init)

#define DECLARE(name) extern uint64_t name(uint64_t);
DEMOS(DECLARE)

typedef struct {
  int64_t v[4];
} arr;

static arr splat(int64_t x) { return (arr){{x, x, x, x}}; }
static int64_t sum4(arr a) { return a.v[0] + a.v[1] + a.v[2] + a.v[3]; }
static arr set(arr a, int64_t i, int64_t x) {
  a.v[i] = x;
  return a;
}

static uint64_t m_zero_trip(uint64_t n) {
  arr a = splat(7);
  uint64_t i = 0;
  for (; i < n; ++i)
    a = set(a, 0, (int64_t)i);
  return (uint64_t)(sum4(a) + (int64_t)i);
}
static uint64_t m_shared_init(uint64_t n) {
  arr a = splat(1), b = a;
  uint64_t i = 0;
  for (; i < n; ++i)
    b = set(b, 0, (int64_t)i + 10);
  return (uint64_t)(sum4(a) * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_field_init(uint64_t n) {
  arr h = splat(2), b = h;
  uint64_t i = 0;
  for (; i < n; ++i)
    b = set(b, 1, (int64_t)i);
  return (uint64_t)(sum4(h) * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_captured_init(uint64_t n) {
  arr a = splat(3), b = a;
  uint64_t i = 0;
  for (; i < n; ++i)
    b = set(b, 2, (int64_t)i);
  return (uint64_t)(sum4(a) * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_unchanged_member(uint64_t n) {
  arr a = splat(4), b = splat(5);
  uint64_t i = 0;
  for (; i < n; ++i)
    b = set(b, 3, (int64_t)i);
  arr a2 = set(a, 0, 100);
  return (uint64_t)(sum4(a2) * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_swapped_members(uint64_t n) {
  arr a = splat(1), b = splat(2);
  uint64_t i = 0;
  for (; i < n; ++i) {
    arr na = set(b, 0, (int64_t)i);
    b = a;
    a = na;
  }
  return (uint64_t)(sum4(a) * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_same_box_twice(uint64_t n) {
  arr x = splat(6), y = x;
  uint64_t i = 0;
  for (; i < n; ++i)
    x = set(x, 0, (int64_t)i);
  return (uint64_t)(sum4(x) * 1000 + sum4(y) + (int64_t)i);
}
static uint64_t m_saved_then_updated(uint64_t n) {
  arr b = splat(1);
  arr saved[64];
  uint64_t i = 0;
  for (; i < n; ++i) {
    saved[i] = b;
    b = set(b, 0, (int64_t)i + 3);
  }
  // The list holds the newest snapshot first.
  int64_t acc = 0;
  for (uint64_t k = n; k-- > 0;)
    acc = acc * 7 + sum4(saved[k]);
  return (uint64_t)(acc * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_stored_in_cell(uint64_t n) {
  arr c = splat(0), b = splat(1);
  uint64_t i = 0;
  for (; i < n; ++i) {
    c = b;
    b = set(b, 1, (int64_t)i + 5);
  }
  return (uint64_t)(sum4(c) * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_yields_field(uint64_t n) {
  arr h = splat(9), b = splat(1);
  uint64_t i = 0;
  for (; i < n; ++i)
    b = i % 2 == 0 ? h : set(b, 0, (int64_t)i);
  return (uint64_t)(sum4(h) * 1000 + sum4(b) + (int64_t)i);
}
static uint64_t m_call_in_body(uint64_t n) {
  arr c = splat(0), b = splat(1), d = splat(2);
  uint64_t i = 0;
  for (; i < n; ++i) {
    b = set(b, 0, (int64_t)i);
    c = d;
    d = set(d, 1, (int64_t)i + 4);
  }
  return (uint64_t)(sum4(c) * 1000000 + sum4(b) * 1000 + sum4(d) + (int64_t)i);
}
static uint64_t m_nested_loops(uint64_t n) {
  arr a = splat(1), keepv = splat(0);
  uint64_t i = 0;
  for (; i < n; ++i) {
    arr b = a;
    for (int64_t j = 0; j < 3; ++j)
      b = set(b, j, (int64_t)i + j);
    arr c = b;
    for (int64_t k = 0; k < 2; ++k)
      c = set(c, 3, k + 50);
    a = b;
    keepv = c;
  }
  return (uint64_t)(sum4(a) * 1000 + sum4(keepv) + (int64_t)i);
}
static arr rec_fill(arr a, uint64_t k) {
  for (;;) {
    for (int64_t j = 0; j < 4; ++j)
      a = set(a, j, (int64_t)k + j);
    if (k == 0)
      return a;
    a = set(a, 0, 40);
    --k;
  }
}
static uint64_t m_loop_in_recursion(uint64_t n) {
  arr kept = splat(8);
  arr x = rec_fill(splat(0), n), y = rec_fill(kept, n);
  return (uint64_t)(sum4(kept) * 1000000 + sum4(x) * 1000 + sum4(y));
}
static uint64_t m_record_shared_init(uint64_t n) {
  uint64_t qn = 0, qm = 1;
  while (qn < n) {
    qm = qm * 3 % 1000003;
    ++qn;
  }
  return 1 * 1000000 + qm + qn;
}
static uint64_t m_arc_shared_init(uint64_t n) {
  arr a = splat(1), b = a, c = splat(2);
  uint64_t i = 0;
  for (; i < n; ++i)
    b = set(b, 0, (int64_t)i + 10);
  for (uint64_t j = 0; j < n; ++j)
    c = set(c, 1, (int64_t)j);
  return (uint64_t)((a.v[0] + a.v[1]) * 1000000 + (b.v[0] + b.v[1]) * 1000 +
                    c.v[0] + c.v[1] + (int64_t)i);
}

int main(void) {
  int failed = 0;
  for (uint64_t n = 0; n < 12; ++n) {
#define CHECK(name)                                                            \
  do {                                                                         \
    uint64_t got = name(n), want = m_##name(n);                                \
    if (got != want) {                                                         \
      fprintf(stderr, "%s(%llu): got %llu, expected %llu\n", #name,            \
              (unsigned long long)n, (unsigned long long)got,                  \
              (unsigned long long)want);                                       \
      failed = 1;                                                              \
    }                                                                          \
  } while (0);
    DEMOS(CHECK)
  }
  return failed;
}
