#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

extern int64_t value_record(int64_t);
extern int64_t tuple(int64_t);
extern int64_t nullable(int64_t);
extern int64_t value_enum(int64_t);
extern int64_t fold(void);

#define ASSERT_EQ(name, actual, expected)                                      \
  do {                                                                         \
    if ((actual) != (expected)) {                                              \
      fprintf(stderr, "FAIL: %s: expected %lld, got %lld\n", name,             \
              (long long)(expected), (long long)(actual));                     \
      abort();                                                                 \
    }                                                                          \
  } while (0)

int main(void) {
  /* 0 calls, 1 call, and more than 1 call of the closure. */
  for (int64_t n = 0; n < 4; n++) {
    ASSERT_EQ("value_record", value_record(n), 7 * n);
    ASSERT_EQ("tuple", tuple(n), 7 * n);
    ASSERT_EQ("nullable", nullable(n), n);
    ASSERT_EQ("value_enum", value_enum(n), n);
  }
  /* 2 + 5 * (8 + 7) */
  ASSERT_EQ("fold", fold(), 77);
  return 0;
}
