//===----------------------------------------------------------------------===//
//
// Part of the Reussir Project, dual licensed under the Apache License v2.0 or
// the MIT License.
// See https://github.com/reussir-lang/reussir/blob/main/LICENSE for license
// information.
// SPDX-License-Identifier: Apache-2.0 OR MIT
//
//===----------------------------------------------------------------------===//
// Driver for array_atomic_ffi_drop.mlir. The cleanup function owns the
// count of an atomic foreign object: it decrements the count and frees the
// object on the last call.

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

extern void *__reussir_allocate(size_t, size_t);
extern void __reussir_deallocate(void *, size_t, size_t);
extern void *make(void *);
extern void *make_atomic(void *);
extern void drop(void *);
extern void drop_atomic(void *);

typedef struct Handle {
  uint32_t count;
  uint32_t id;
} Handle;
static unsigned calls, freed;

void atomic_cleanup(void *box) {
  Handle *handle = box;
  ++calls;
  if (__atomic_sub_fetch(&handle->count, 1, __ATOMIC_ACQ_REL))
    return;
  ++freed;
  __reussir_deallocate(handle, 8, sizeof(*handle));
}

static Handle *new_handle(void) {
  Handle *handle = __reussir_allocate(8, sizeof(Handle));
  *handle = (Handle){1, 7};
  return handle;
}

// `make` retains the handle once for each of the four slots and releases
// its own reference (one cleanup call). The drop releases each slot.
static int check(const char *name, void *(*make_fn)(void *),
                 void (*drop_fn)(void *)) {
  calls = freed = 0;
  Handle *handle = new_handle();
  void *array = make_fn(handle);
  uint32_t count = handle->count;
  drop_fn(array);
  if (count != 4 || calls != 5 || freed != 1) {
    fprintf(stderr, "%s: count %u, cleanup calls %u, freed %u\n", name, count,
            calls, freed);
    return 1;
  }
  return 0;
}

int main(void) {
  int failed = check("plain array", make, drop);
  failed |= check("atomic array", make_atomic, drop_atomic);
  return failed ? EXIT_FAILURE : EXIT_SUCCESS;
}
