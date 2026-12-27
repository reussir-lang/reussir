#include <stdint.h>

uint64_t cold_sum_ffi(uint64_t x, uint64_t y);
uint64_t cold_mixed_ffi(uint64_t n);

static uint64_t sum(uint64_t x, uint64_t y) {
  return x * 10 + y * 3 + y * (y + 1) / 2;
}

static uint64_t mixed(uint64_t n) {
  uint64_t a = 1, b = 2, c = 3;
  for (uint64_t left = n; left > 0; --left) {
    if (left % 7 == 0) {
      a += sum(left, b % 5);
    } else {
      uint64_t old = a;
      a = a * 3 + c;
      b ^= old;
      c = c + 1 + left;
    }
  }
  return (a ^ b) + c;
}

int main(void) {
  if (cold_sum_ffi(5, 4) != sum(5, 4))
    return 1;
  return cold_mixed_ffi(30) == mixed(30) ? 0 : 2;
}
