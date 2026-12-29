#include <stdint.h>
#include <stdio.h>

#define DECLARE(name) extern int64_t name##_ffi(int64_t)
DECLARE(one);
DECLARE(two);
DECLARE(again);
DECLARE(nested);
DECLARE(ignored);
DECLARE(unfrozen);
DECLARE(repeated);

static int check(const char *name, int64_t actual, int64_t expected) {
  if (actual == expected)
    return 0;
  fprintf(stderr, "%s: got %lld, expected %lld\n", name, (long long)actual,
          (long long)expected);
  return 1;
}

int main(void) {
  return check("one", one_ffi(42), 42) | check("two", two_ffi(3), 610) |
         check("again", again_ffi(3), 610) |
         check("nested", nested_ffi(4), 57413) |
         check("ignored", ignored_ffi(9), 9) |
         check("unfrozen", unfrozen_ffi(6), 6) |
         check("repeated", repeated_ffi(4), 14);
}
