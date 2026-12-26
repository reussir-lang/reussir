#include <stdint.h>
#include <stdio.h>

extern int64_t test(void);

int main(void) {
  int64_t got = test();
  if (got != 1323) {
    fprintf(stderr, "FAIL: expected 1323, got %lld\n", (long long)got);
    return 1;
  }
  return 0;
}
