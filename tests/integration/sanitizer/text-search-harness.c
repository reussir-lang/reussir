//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for text-search-asan.rr: the number of lengths, from the one it
// passes on, at which a search answered wrongly.

extern unsigned long long reussir_main(unsigned long long first);

int main(void) { return reussir_main(0) == 0 ? 0 : 1; }
