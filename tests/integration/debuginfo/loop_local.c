#include <stdint.h>
#include <stdlib.h>

extern uint64_t loop_local_ffi(uint64_t n);

int main(void) {
  if (loop_local_ffi(4000000) != 7999998000000)
    abort();
  return 0;
}
