#include <stdio.h>
#include <stdlib.h>

extern long test_call_ffi(void);
extern long test_shared_ffi(void);
extern long test_partial_ffi(void);
extern long test_member_ffi(void);
extern long test_unused_ffi(void);
extern long test_tree_and_match_ffi(void);

static void expect(const char *name, long got, long want) {
  if (got != want) {
    fprintf(stderr, "%s: got %ld, want %ld\n", name, got, want);
    exit(1);
  }
}

int main(void) {
  expect("call", test_call_ffi(), 111);
  expect("shared", test_shared_ffi(), 111 + 112 + 113);
  expect("partial", test_partial_ffi(), 42 + 43 + 11);
  expect("member", test_member_ffi(), 8 + 1000);
  expect("unused", test_unused_ffi(), 7);
  expect("tree_and_match", test_tree_and_match_ffi(), 15 + 2);
  return 0;
}
