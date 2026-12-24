#include <assert.h>
#include <stdint.h>
extern uint64_t substitution_order(uint64_t);
extern uint64_t substitution_managed(void);
extern uint64_t substitution_bodies(uint64_t);
extern uint64_t substitution_recursive(uint64_t);
extern uint64_t substitution_regions(uint64_t);
int main(void) {
  assert(substitution_order(0) == 33);
  assert(substitution_order(7) == 54);
  for (int i = 0; i < 100; ++i)
    assert(substitution_managed() == 24);
  assert(substitution_bodies(0) == 6 + 2 + 6 + 7);
  assert(substitution_bodies(3) == 6 + 2 + 9 + 7);
  assert(substitution_recursive(0) == 1);
  assert(substitution_recursive(3) == 18);
  assert(substitution_recursive(4) == 25);
  assert(substitution_regions(5) == 33);
  return 0;
}
