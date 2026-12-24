#include <stdint.h>

extern uint64_t closure_wpd_packages_total(uint64_t count);

/* 61 from dep::first(3), 88 from the same steps with the start value 2. */
int main(void) { return closure_wpd_packages_total(3) == 149 ? 0 : 1; }
