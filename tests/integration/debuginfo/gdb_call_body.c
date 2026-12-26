#include <stdint.h>
#include <stdlib.h>

extern uint64_t gdb_call_body_ffi(uint64_t n, uint64_t extra);

int main(void) {
  /* (40 + 2) + (40 + 3) + ((40 + 30) * 2 + 30) */
  if (gdb_call_body_ffi(40, 2) != 255)
    abort();
  return 0;
}
