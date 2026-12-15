#include <stdio.h>
#include <stdlib.h>

extern long test_build_ffi(void);
extern long test_cow_ffi(void);
extern long test_counted_elements_ffi(void);
extern long test_dim_ffi(void);
extern long test_dynamic_ffi(void);

static void expect(const char *name, long got, long want) {
  if (got != want) {
    fprintf(stderr, "%s: got %ld, want %ld\n", name, got, want);
    exit(1);
  }
}

int main(void) {
  expect("build", test_build_ffi(), 20 + 12);
  expect("cow", test_cow_ffi(), 13 * 1000 + 112);
  expect("counted_elements", test_counted_elements_ffi(), 21 * 1000 + 327);
  expect("dim", test_dim_ffi(), 23 + 4);
  expect("dynamic", test_dynamic_ffi(), 5 + 5 + 5 + 40);
  return 0;
}
