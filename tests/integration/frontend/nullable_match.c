#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

extern int32_t read_wrapped_ffi(int32_t);
extern int32_t read_empty_ffi(void);
extern int32_t drop_unmatched_ffi(int32_t);
extern uint64_t second_ffi(uint64_t);
extern uint64_t end_of_list_ffi(uint64_t);
extern int32_t whole_ffi(int32_t);
extern int32_t whole_alias_ffi(int32_t);
extern int32_t whole_after_payload_ffi(int32_t);
extern int32_t whole_in_guard_ffi(int32_t);
extern int32_t whole_member_ffi(int32_t);

#define EXPECT(what, got, want)                                                \
  do {                                                                         \
    long long g = (long long)(got), w = (long long)(want);                     \
    if (g != w) {                                                              \
      fprintf(stderr, "FAIL %s: got %lld want %lld\n", what, g, w);            \
      abort();                                                                 \
    }                                                                          \
  } while (0)

int main(void) {
  EXPECT("read_wrapped", read_wrapped_ffi(42), 42);
  EXPECT("read_empty", read_empty_ffi(), -1);
  EXPECT("drop_unmatched", drop_unmatched_ffi(5), 7);
  EXPECT("second", second_ffi(41), 42);           /* tail.v = v + 1 */
  EXPECT("end_of_list", end_of_list_ffi(7), 108); /* tail.v + 100 */
  EXPECT("whole", whole_ffi(4), 405);
  EXPECT("whole_alias", whole_alias_ffi(21), 42);
  EXPECT("whole_after_payload(dot)", whole_after_payload_ffi(0), 100);
  EXPECT("whole_after_payload(null)", whole_after_payload_ffi(-1), 200);
  EXPECT("whole_after_payload(pair)", whole_after_payload_ffi(3), 3);
  EXPECT("whole_in_guard(big)", whole_in_guard_ffi(11), 11);
  EXPECT("whole_in_guard(small)", whole_in_guard_ffi(5), 1005);
  EXPECT("whole_member", whole_member_ffi(30), 38);
  /* Second round: surface double-free / use-after-free in the rc paths. */
  EXPECT("read_wrapped#2", read_wrapped_ffi(-3), -3);
  EXPECT("second#2", second_ffi(0), 1);
  return 0;
}
