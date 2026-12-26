#include <stdint.h>

extern uint64_t extern_private_generic_ten(void);
extern uint64_t extern_private_generic_seven(void);
extern uint64_t extern_private_generic_six(void);

int main(void) {
  if (extern_private_generic_ten() != 79)
    return 1;
  if (extern_private_generic_seven() != 51)
    return 2;
  return extern_private_generic_six() == 26 ? 0 : 3;
}
