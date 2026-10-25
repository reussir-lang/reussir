//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for bigint_huge_literal.rr. Each decimal digit of the result is one
// check. The driver supplies the 3, so the compiler cannot fold the power.

extern long long reussir_main(unsigned long long three);

int main(void) { return reussir_main(3) == 111 ? 0 : 1; }
