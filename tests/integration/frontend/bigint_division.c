//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for bigint_division.rr: independent properties, one decimal digit
// each; with an argument, divides a heap integer by zero instead, with two an
// immediate one.

extern long long reussir_main(void);
extern long long divide_by(unsigned long long divisor);
extern long long nat_intrinsics(unsigned long long one);
extern long long floor_divide_by(unsigned long long divisor);

int main(int argc, char **argv) {
  (void)argv;
  if (argc > 2)
    return (int)floor_divide_by(0);
  if (argc > 1)
    return (int)divide_by(0);
  return reussir_main() == 1111 && nat_intrinsics(1) == 111 ? 0 : 1;
}
