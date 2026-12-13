//! Direct allocator entry points for the Reussir language heap.
//!
//! The runtime no longer routes the language heap through Rust's `GlobalAlloc`.
//! `GlobalAlloc::dealloc`/`realloc` require the block's `Layout`, but an
//! unpinned decrement of a non-uniform per-constructor variant frees a
//! `token<?>` whose size is not known at the call site. Instead the heap talks
//! to a *size-recovering* allocator directly (mimalloc: `mi_free`/`mi_realloc`
//! recover the block from the pointer; dlmalloc later). That lets a `token<?>`
//! be a bare pointer with no carried size — no fat `{ptr,size}` value and no
//! per-arm size computation at the free site. The linked allocator is always
//! size-recovering; there is no `Layout`-tracking fallback.
//!
//! Two ABIs coexist: the *sized* `__reussir_deallocate`/`__reussir_reallocate`
//! (static tokens still pass their known size, ignored by the backend) and the
//! *unsized* `__reussir_dealloc_unsized`/`__reussir_realloc_unsized` (dynamic
//! `token<?>`), which pass only the pointer (and, for realloc, the new
//! alignment + size).
//!
//! The language reallocs do NOT preserve the block's contents (#362): every
//! `token.realloc` resizes a *dead* donor whose storage the acceptor is about
//! to overwrite with a freshly constructed object — the compiler already
//! declares the entry points `allockind("realloc,uninitialized,...")`. So the
//! backend resizes in place when the existing block satisfies the new layout
//! and otherwise does a plain free + alloc, never a copying `realloc`. Only
//! `ReussirGlobalAlloc::realloc` keeps the copying path — Rust's
//! `GlobalAlloc::realloc` contract requires it.

/// snmalloc backend (opt-in with the `snmalloc` feature). `sn_free` and
/// `sn_rust_usable_size` find the block from the pointer.
#[cfg(all(feature = "snmalloc", not(miri)))]
mod backend {
    use snmalloc_sys as ffi;

    /// snmalloc has no separate aligned path. It rounds the size up to a
    /// multiple of `align`, and each size class aligns its blocks to the
    /// largest power of two that divides the class size.
    #[inline]
    pub unsafe fn alloc(align: usize, size: usize) -> *mut u8 {
        unsafe { ffi::sn_rust_alloc(align, size).cast() }
    }

    /// The compiler passes a constant `size` at natural alignment, so the
    /// size is already its own aligned size.
    #[inline]
    pub unsafe fn alloc_small(size: usize) -> *mut u8 {
        unsafe { ffi::sn_malloc(size).cast() }
    }

    #[inline]
    pub unsafe fn free(ptr: *mut u8) {
        unsafe { ffi::sn_free(ptr.cast()) }
    }

    #[inline]
    pub unsafe fn realloc(
        ptr: *mut u8,
        old_size: usize,
        new_align: usize,
        new_size: usize,
    ) -> *mut u8 {
        unsafe { ffi::sn_rust_realloc(ptr.cast(), new_align, old_size, new_size).cast() }
    }

    /// Resize a block whose contents are dead. The policy is the same as for
    /// the mimalloc backend: keep a block that fits and is at most twice the
    /// new size, otherwise free it and allocate.
    #[inline]
    pub unsafe fn realloc_dead(ptr: *mut u8, new_align: usize, new_size: usize) -> *mut u8 {
        unsafe {
            let usable = ffi::sn_rust_usable_size(ptr.cast());
            if (ptr as usize).is_multiple_of(new_align)
                && new_size <= usable
                && new_size >= usable / 2
            {
                return ptr;
            }
            ffi::sn_free(ptr.cast());
            alloc(new_align, new_size)
        }
    }
}

/// mimalloc backend (production). Its free/realloc recover the block size from
/// the pointer, so no size is needed to free or grow.
#[cfg(all(feature = "mimalloc", not(feature = "snmalloc"), not(miri)))]
mod backend {
    use libmimalloc_sys as ffi;

    /// `MI_MAX_ALIGN_SIZE`: the alignment mimalloc's plain entry points
    /// guarantee for naturally aligned sizes. Must match the value mimalloc is
    /// built with (`.cargo/config.toml` sets `-DMI_MAX_ALIGN_SIZE=8`): the 8
    /// unlocks 8-granular size-classes so a 24-byte variant box stays 24
    /// bytes. A natural bin already satisfies `align` whenever
    /// `align <= 8` and `size` is a multiple of `align`, so such requests
    /// (every rc box among them — Reussir boxes are <=8-aligned) take the
    /// plain fast path; anything over-aligned goes through the aligned path.
    const MI_MAX_ALIGN_SIZE: usize = 8;

    #[inline]
    const fn naturally_aligned(size: usize, align: usize) -> bool {
        align <= MI_MAX_ALIGN_SIZE && size.is_multiple_of(align)
    }

    #[inline]
    pub unsafe fn alloc(align: usize, size: usize) -> *mut u8 {
        unsafe {
            if naturally_aligned(size, align) {
                ffi::mi_malloc(size).cast()
            } else {
                ffi::mi_malloc_aligned(size, align).cast()
            }
        }
    }

    /// Allocate a *small, naturally aligned* block: the compiler only emits
    /// calls with a constant `size <= MI_SMALL_SIZE_MAX` (1024) whose
    /// requested alignment is natural (`align <= 8` and dividing `size`), so
    /// the generic wrapper's alignment/divisibility checks and mimalloc's
    /// own size classification are all discharged statically. `mi_malloc_small`
    /// indexes the heap's direct small-page table without a bounds check in
    /// release builds — the size precondition is load-bearing.
    #[inline]
    pub unsafe fn alloc_small(size: usize) -> *mut u8 {
        debug_assert!(size <= ffi::MI_SMALL_SIZE_MAX);
        unsafe { ffi::mi_malloc_small(size).cast() }
    }

    #[inline]
    pub unsafe fn free(ptr: *mut u8) {
        unsafe { ffi::mi_free(ptr.cast()) }
    }

    #[inline]
    pub unsafe fn realloc(
        ptr: *mut u8,
        _old_size: usize,
        new_align: usize,
        new_size: usize,
    ) -> *mut u8 {
        // The result only has to satisfy the (new) alignment; mi_realloc accepts
        // blocks from either path and recovers the old size itself.
        unsafe {
            if naturally_aligned(new_size, new_align) {
                ffi::mi_realloc(ptr.cast(), new_size).cast()
            } else {
                ffi::mi_realloc_aligned(ptr.cast(), new_size, new_align).cast()
            }
        }
    }

    /// Resize a block whose contents are dead — the language-heap realloc.
    /// Keeps the block when it already satisfies the new layout (mimalloc
    /// recovers the usable size from the pointer, so a same-bin resize — the
    /// pairing TokenReuse prefers — is pointer-identity); otherwise free +
    /// alloc, skipping mi_realloc's copy of the dead contents. The
    /// `usable / 2` floor mirrors mi_realloc's shrink policy: a much smaller
    /// object moves to a right-sized block instead of squatting on a big one.
    #[inline]
    pub unsafe fn realloc_dead(ptr: *mut u8, new_align: usize, new_size: usize) -> *mut u8 {
        unsafe {
            let usable = ffi::mi_usable_size(ptr.cast());
            if (ptr as usize).is_multiple_of(new_align)
                && new_size <= usable
                && new_size >= usable / 2
            {
                return ptr;
            }
            ffi::mi_free(ptr.cast());
            alloc(new_align, new_size)
        }
    }
}

/// Fallback backend for builds without the mimalloc backend: the sanitizer
/// runtime variants (built `--no-default-features`), `miri` (mimalloc's C can't
/// run in the interpreter), and lean embeddings like reussir-jit. It calls the
/// platform C allocator directly — size-recovering (so the unsized `token<?>`
/// ABI works), *interposed by the sanitizers* (so ASan/LSan/MSan see the
/// runtime's allocations, which they cannot through mimalloc's or dlmalloc's
/// private heaps), and shimmed by miri. Never used in production.
///
/// The allocator family differs by platform (see the inner impls): Unix uses
/// `malloc`/`posix_memalign` (both released by the same `free`), while Windows
/// uses the UCRT `_aligned_*` family (whose blocks must be released with
/// `_aligned_free`). Either way the unsized free needs only the pointer.
#[cfg(any(not(any(feature = "mimalloc", feature = "snmalloc")), miri))]
mod backend {
    // Unix: use malloc only when its size-dependent alignment suffices;
    // otherwise request alignment explicitly without padding the size.
    // Both are released by the same `free`, so the pointer-only unsized free
    // stays unambiguous.
    #[cfg(not(windows))]
    mod imp {
        use core::ffi::c_void;

        const MALLOC_ALIGN: usize = std::mem::align_of::<libc::max_align_t>();

        #[inline]
        const fn malloc_aligned(align: usize, size: usize) -> bool {
            // Small malloc requests need only be aligned for types that fit
            // in the requested size. Miri models this weaker guarantee.
            align <= MALLOC_ALIGN && align <= size
        }

        #[inline]
        pub unsafe fn alloc(align: usize, size: usize) -> *mut u8 {
            if malloc_aligned(align, size) {
                unsafe { libc::malloc(size) as *mut u8 }
            } else {
                let mut ptr: *mut c_void = core::ptr::null_mut();
                // POSIX requires a power-of-two multiple of sizeof(void*),
                // including when the requested alignment itself is smaller.
                let align = align.max(std::mem::size_of::<*mut c_void>());
                if unsafe { libc::posix_memalign(&mut ptr, align, size) } != 0 {
                    return core::ptr::null_mut();
                }
                ptr as *mut u8
            }
        }

        #[inline]
        pub unsafe fn free(ptr: *mut u8) {
            unsafe { libc::free(ptr as *mut c_void) }
        }

        #[inline]
        pub unsafe fn realloc(
            ptr: *mut u8,
            old_size: usize,
            align: usize,
            new_size: usize,
        ) -> *mut u8 {
            // Only pass malloc-origin blocks to realloc, and only when its
            // result guarantees the requested alignment. A small shrink can
            // lose alignment even when the original allocation had enough.
            if malloc_aligned(align, old_size) && malloc_aligned(align, new_size) {
                return unsafe { libc::realloc(ptr.cast(), new_size).cast() };
            }
            let new_ptr = unsafe { alloc(align, new_size) };
            if !new_ptr.is_null() {
                unsafe {
                    std::ptr::copy_nonoverlapping(ptr, new_ptr, old_size.min(new_size));
                    free(ptr);
                }
            }
            new_ptr
        }
    }

    // Windows (MSVC/UCRT): the CRT has neither `posix_memalign` nor a
    // `free`-compatible C11 `aligned_alloc` — its only aligned family is
    // `_aligned_malloc`/`_aligned_realloc`/`_aligned_free`, and those blocks
    // *must* be released with `_aligned_free` (calling `free` on them, or
    // `_aligned_free` on a `malloc` block, is undefined). The unsized free is
    // handed only a pointer and cannot tell the two apart, so route *every*
    // allocation through the aligned family uniformly.
    #[cfg(windows)]
    mod imp {
        use core::ffi::c_void;

        // Declared directly rather than via `libc` so this fallback never
        // depends on which of the UCRT aligned entry points the `libc` crate
        // happens to surface for the MSVC target. (msvc targets resolve these
        // from ucrt.lib; mingw's msvcrt also exports them, but the gnu target
        // is untested in CI.)
        unsafe extern "C" {
            fn _aligned_malloc(size: usize, alignment: usize) -> *mut c_void;
            fn _aligned_free(memblock: *mut c_void);
            fn _aligned_realloc(
                memblock: *mut c_void,
                size: usize,
                alignment: usize,
            ) -> *mut c_void;
        }

        /// `_aligned_realloc` forbids changing a block's alignment, so alloc
        /// and realloc must normalize `align` the same way. Rust's copying
        /// realloc keeps its Layout's alignment, including requests above 16.
        /// Language-heap resizing uses the separate free + alloc path.
        const MIN_ALIGN: usize = 16;

        #[inline]
        fn norm_align(align: usize) -> usize {
            align.max(MIN_ALIGN)
        }

        #[inline]
        pub unsafe fn alloc(align: usize, size: usize) -> *mut u8 {
            unsafe { _aligned_malloc(size, norm_align(align)) as *mut u8 }
        }

        #[inline]
        pub unsafe fn free(ptr: *mut u8) {
            unsafe { _aligned_free(ptr as *mut c_void) }
        }

        #[inline]
        pub unsafe fn realloc(
            ptr: *mut u8,
            _old_size: usize,
            new_align: usize,
            new_size: usize,
        ) -> *mut u8 {
            unsafe {
                _aligned_realloc(ptr as *mut c_void, new_size, norm_align(new_align)) as *mut u8
            }
        }
    }

    pub use imp::{alloc, free, realloc};

    /// The small-block entry under the fallback backend: the platform
    /// allocators have no small fast path, so this is the plain (sanitizer-
    /// interposable) allocation at natural alignment. The compiler-side
    /// contract (size <= 1024, natural alignment) still holds; it is simply
    /// not needed here.
    #[inline]
    pub unsafe fn alloc_small(size: usize) -> *mut u8 {
        unsafe { imp::alloc(8, size) }
    }

    /// Resize a block whose contents are dead — the language-heap realloc.
    /// The platform allocators expose no portable usable-size query, so this
    /// is always free + alloc. That is not just simple but *diagnostic*: the
    /// result is always a fresh block, so generated code that wrongly reads
    /// the donor's contents after a `token.realloc` fails loudly under the
    /// sanitizers/miri instead of being masked by an in-place resize.
    #[inline]
    pub unsafe fn realloc_dead(ptr: *mut u8, new_align: usize, new_size: usize) -> *mut u8 {
        unsafe {
            imp::free(ptr);
            imp::alloc(new_align, new_size)
        }
    }
}

/// The runtime's `#[global_allocator]`: forwards Rust's own allocations
/// (`Vec`/`Box`, the region headers freed through `std::alloc`, hashbrown, …)
/// to the *same* backend the language heap uses. This is essential, not
/// cosmetic: runtime-internal allocations and `__reussir_*` blocks cross — a
/// region cell is allocated by generated code via `__reussir_allocate` yet its
/// memory is released through `std::alloc::dealloc` — so both sides must be one
/// allocator.
///
/// Reussir keeps Rust-side allocations at least 16-byte aligned, even when
/// their `Layout` asks for less. This is a project policy, not a requirement
/// of Rust's `GlobalAlloc` contract. Size classes and alignment are distinct:
/// an 8-byte block can be 16-aligned, but not every block in an 8-byte bin is.
/// The language heap (`__reussir_*`) still uses the backend directly, keeping
/// its 8-byte-granular small bins and pointer-only free/realloc ABI.
pub struct ReussirGlobalAlloc;

/// Reussir's minimum alignment for Rust-side allocations, independent of
/// the language heap's minimum size class.
const GLOBAL_MAX_ALIGN: usize = 16;

/// Choose a backing size without changing the caller's `Layout` or alignment.
/// With mimalloc v2 and `MI_MAX_ALIGN_SIZE=8`, a 24-byte request aligned to 16
/// may need an interior pointer into a larger block. That marks the whole
/// page for the slower aligned-free path, including its language-heap cells.
/// Rounding to 32 instead selects a bin whose blocks are already 16-aligned
/// (`mi_malloc_is_naturally_aligned`, `_mi_segment_page_start_from_slice`).
/// This targets the 16-byte policy; higher requested alignments still use
/// the backend's aligned allocation path and can still need interior pointers.
///
/// Only mimalloc v2 gets this optimization. v3's page layout does not give
/// the same guarantee for non-power-of-two bins. The libc/Miri fallback gets
/// the exact requested size so the extra bytes cannot hide an overrun.
/// Mimalloc free recovers the block from its pointer, and its copying realloc
/// recovers the usable size. Callers keep their original, unrounded Layout;
/// the libc copying path uses that Layout's size instead.
/// Valid alloc/realloc sizes are at most `isize::MAX`, so rounding to 16 cannot
/// overflow `usize`. An excessive rounded size is rejected by mimalloc.
#[inline]
const fn global_size(size: usize) -> usize {
    if cfg!(all(
        feature = "mimalloc",
        not(feature = "mimalloc-v3"),
        not(feature = "snmalloc"),
        not(miri)
    )) {
        size.next_multiple_of(GLOBAL_MAX_ALIGN)
    } else {
        size
    }
}

unsafe impl std::alloc::GlobalAlloc for ReussirGlobalAlloc {
    #[inline]
    unsafe fn alloc(&self, layout: std::alloc::Layout) -> *mut u8 {
        unsafe {
            backend::alloc(
                layout.align().max(GLOBAL_MAX_ALIGN),
                global_size(layout.size()),
            )
        }
    }
    #[inline]
    unsafe fn dealloc(&self, ptr: *mut u8, _layout: std::alloc::Layout) {
        unsafe { backend::free(ptr) }
    }
    #[inline]
    unsafe fn realloc(&self, ptr: *mut u8, layout: std::alloc::Layout, new_size: usize) -> *mut u8 {
        unsafe {
            backend::realloc(
                ptr,
                layout.size(),
                layout.align().max(GLOBAL_MAX_ALIGN),
                global_size(new_size),
            )
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn __reussir_allocate(align: usize, size: usize) -> *mut u8 {
    let ptr = unsafe { backend::alloc(align, size) };
    if ptr.is_null() {
        unsafe { crate::panic!("allocation failed") };
    }
    ptr
}

/// Allocate a block whose layout the compiler proved *small and naturally
/// aligned*: constant `size <= 1024` (mimalloc's `MI_SMALL_SIZE_MAX` — the
/// shared contract in `include/Reussir/Support/AllocatorBinModel.h`) with
/// `align <= 8` dividing it. This is the sized fast path of
/// `__reussir_allocate` with every runtime check discharged at compile time;
/// the OOM contract is identical.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn __reussir_allocate_small(size: usize) -> *mut u8 {
    let ptr = unsafe { backend::alloc_small(size) };
    if ptr.is_null() {
        unsafe { crate::panic!("allocation failed") };
    }
    ptr
}

/// Free a statically sized token. The size/align are the caller's record of the
/// block; a size-recovering backend ignores them.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn __reussir_deallocate(ptr: *mut u8, _align: usize, _size: usize) {
    if !ptr.is_null() {
        unsafe { backend::free(ptr) };
    }
}

/// Free a dynamic `token<?>`: only the pointer is known — the backend recovers
/// the block size.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn __reussir_dealloc_unsized(ptr: *mut u8) {
    if !ptr.is_null() {
        unsafe { backend::free(ptr) };
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn __reussir_reallocate(
    ptr: *mut u8,
    _old_align: usize,
    _old_size: usize,
    new_align: usize,
    new_size: usize,
) -> *mut u8 {
    unsafe { __reussir_realloc_unsized(ptr, new_align, new_size) }
}

/// Resize a dynamic `token<?>` to `new_size`/`new_align`: the old size is not
/// supplied — the backend recovers it. The block's contents are NOT preserved
/// (see the module docs): the donor is dead, so a cross-bin resize is a plain
/// free + alloc instead of a copying realloc.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn __reussir_realloc_unsized(
    ptr: *mut u8,
    new_align: usize,
    new_size: usize,
) -> *mut u8 {
    if ptr.is_null() {
        return unsafe { __reussir_allocate(new_align, new_size) };
    }
    let ptr = unsafe { backend::realloc_dead(ptr, new_align, new_size) };
    if ptr.is_null() {
        unsafe { crate::panic!("reallocation failed") };
    }
    ptr
}

/// Allocation hook of the rcgmp integer runtime (`RCGMP/Runtime/Allocation.h`).
/// The runtime is built without its default hooks, so heap integers live on the
/// language heap and share its out-of-memory behavior.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rcgmp_allocate(size: usize, alignment: usize) -> *mut u8 {
    unsafe { __reussir_allocate(alignment, size) }
}

/// Deallocation hook of the rcgmp integer runtime, the counterpart of
/// [`rcgmp_allocate`].
#[unsafe(no_mangle)]
pub unsafe extern "C" fn rcgmp_dealloc(pointer: *mut u8, size: usize, alignment: usize) {
    unsafe { __reussir_deallocate(pointer, alignment, size) }
}

#[cfg(test)]
mod tests {
    /// Alloc → grow (realloc) → free, straight through the selected backend.
    /// Asserts only what the ABI promises: non-null, requested alignment, and
    /// that the result is a writable block freeable by the pointer-only free.
    /// Deliberately NO content-preservation check — the language-heap realloc
    /// resizes a *dead* donor's storage and does not copy (#362).
    /// Cfg-agnostic on purpose: under the default feature
    /// this exercises the mimalloc backend, under `--no-default-features` the
    /// platform fallback (Unix `malloc`/`posix_memalign`, Windows
    /// `_aligned_*`), and under miri the shimmed fallback — the same paths the
    /// language heap and `ReussirGlobalAlloc` use in each configuration.
    /// Include over-aligned requests supported by the copying realloc path.
    #[test]
    fn backend_alloc_realloc_free() {
        for align in [1usize, 8, 16, 64] {
            unsafe {
                let p = super::backend::alloc(align, 24);
                assert!(!p.is_null());
                assert_eq!(p as usize % align.max(1), 0, "align {align}");
                let q = super::backend::realloc(p, 24, align, 40);
                assert!(!q.is_null());
                assert_eq!(q as usize % align.max(1), 0, "align {align}");
                // Touch the full grown extent (miri/ASan validate the block).
                for i in 0..40 {
                    q.add(i).write(i as u8);
                }
                super::backend::free(q);
            }
        }
    }

    /// The rcgmp hooks take `(size, alignment)`, the reverse of the language
    /// heap's entry points.
    #[test]
    fn rcgmp_hooks_allocate_aligned_blocks() {
        unsafe {
            let p = super::rcgmp_allocate(40, 16);
            assert!(!p.is_null());
            assert_eq!(p as usize % 16, 0);
            for i in 0..40 {
                p.add(i).write(i as u8);
            }
            super::rcgmp_dealloc(p, 40, 16);
        }
    }

    /// Over-aligned allocation: the aligned path on every backend.
    #[test]
    fn backend_over_aligned_alloc() {
        unsafe {
            let p = super::backend::alloc(64, 24);
            assert!(!p.is_null());
            assert_eq!(p as usize % 64, 0);
            super::backend::free(p);
        }
    }

    /// The dead-contents resize behind the language reallocs. Asserts the ABI
    /// (non-null, aligned, writable, pointer-only-freeable) across a within-bin
    /// grow, a cross-bin grow, and a large shrink; contents are dead by
    /// contract so none are checked.
    #[test]
    fn backend_realloc_dead() {
        unsafe {
            let p = super::backend::alloc(8, 24);
            assert!(!p.is_null());
            // A resize the block already fits (same bin): mimalloc keeps it,
            // so this must be pointer-identity there. The fallback always
            // moves — no identity assert for it.
            let q = super::backend::realloc_dead(p, 8, 24);
            assert!(!q.is_null());
            #[cfg(all(any(feature = "mimalloc", feature = "snmalloc"), not(miri)))]
            assert_eq!(q, p, "a fitting resize stays in place");
            // Cross-bin grow: relocates without copying the dead contents.
            let r = super::backend::realloc_dead(q, 8, 4096);
            assert!(!r.is_null());
            assert_eq!(r as usize % 8, 0);
            for i in 0..4096 {
                r.add(i).write(i as u8);
            }
            // Large shrink: moves to a right-sized block (mi_realloc's shrink
            // policy) rather than squatting on the big one.
            let s = super::backend::realloc_dead(r, 8, 16);
            assert!(!s.is_null());
            assert_eq!(s as usize % 8, 0);
            s.cast::<u64>().write(42);
            super::backend::free(s);
        }
    }

    /// Preserve the requested contents and alignment through grow and shrink,
    /// freeing with the caller's unrounded layout. Also exercise alloc_zeroed.
    #[test]
    fn global_alloc_preserves_alignment_and_contents() {
        use std::alloc::{GlobalAlloc, Layout};
        let a = super::ReussirGlobalAlloc;
        // Keep the same boundary shapes under Miri, with fewer large buffers.
        let limit = if cfg!(miri) { 17 } else { 144 };
        let large: &[usize] = if cfg!(miri) {
            &[24, 65, 129]
        } else {
            &[255, 1000, 4097, 9000, 70_000, 1 << 20, (16 << 20) + 8]
        };
        for size in (1..=limit).chain(large.iter().copied()) {
            for align in [1usize, 2, 4, 8, 16, 32, 64] {
                let layout = Layout::from_size_align(size, align).unwrap();
                let grown = size + size / 2 + 1;
                unsafe {
                    let p = a.alloc(layout);
                    assert!(!p.is_null());
                    assert_eq!(p as usize % align.max(16), 0, "alloc {size} align {align}");
                    p.write_bytes(0xA5, size);
                    let z = a.alloc_zeroed(layout);
                    assert!(!z.is_null());
                    assert_eq!(
                        z as usize % align.max(16),
                        0,
                        "alloc_zeroed {size} align {align}"
                    );
                    assert!(std::slice::from_raw_parts(z, size).iter().all(|&b| b == 0));
                    let q = a.realloc(p, layout, grown);
                    assert!(!q.is_null());
                    assert_eq!(
                        q as usize % align.max(16),
                        0,
                        "realloc {size} -> {grown} align {align}"
                    );
                    assert!(
                        std::slice::from_raw_parts(q, size)
                            .iter()
                            .all(|&b| b == 0xA5)
                    );
                    let r = a.realloc(q, Layout::from_size_align(grown, align).unwrap(), size);
                    assert!(!r.is_null());
                    assert_eq!(
                        r as usize % align.max(16),
                        0,
                        "realloc {grown} -> {size} align {align}"
                    );
                    assert!(
                        std::slice::from_raw_parts(r, size)
                            .iter()
                            .all(|&b| b == 0xA5)
                    );
                    a.dealloc(r, layout);
                    a.dealloc(z, layout);
                }
            }
        }
    }

    #[test]
    fn global_size_backend_policy() {
        // Include the largest legal alignment-1 request: rounding may exceed
        // isize::MAX, but must not wrap usize before mimalloc rejects it.
        let sizes = [1, 8, 16, 24, 40, 56, 64, 65, isize::MAX as usize];
        let expected = if cfg!(all(
            feature = "mimalloc",
            not(feature = "mimalloc-v3"),
            not(feature = "snmalloc"),
            not(miri)
        )) {
            [16, 16, 16, 32, 48, 64, 64, 80, (isize::MAX as usize) + 1]
        } else {
            sizes
        };
        assert_eq!(sizes.map(super::global_size), expected);
    }

    /// A rejected growth must leave the old pointer and contents owned by us.
    #[cfg(all(any(feature = "mimalloc", feature = "snmalloc"), not(miri)))]
    #[test]
    fn global_realloc_failure_preserves_allocation() {
        use std::alloc::{GlobalAlloc, Layout};
        let a = super::ReussirGlobalAlloc;
        let layout = Layout::from_size_align(24, 1).unwrap();
        unsafe {
            let p = a.alloc(layout);
            assert!(!p.is_null());
            p.write_bytes(0xA5, layout.size());
            // Valid for alignment 1, but exceeds the allocator's limit.
            assert!(a.realloc(p, layout, isize::MAX as usize).is_null());
            assert!(
                std::slice::from_raw_parts(p, layout.size())
                    .iter()
                    .all(|&b| b == 0xA5)
            );
            a.dealloc(p, layout);
        }
    }

    /// Check the selected backing bin, using the linked allocator's actual
    /// geometry (24-byte bins are not enabled in every build). Usable size
    /// alone does not prove that a pointer is a block start; check that below.
    #[cfg(all(
        feature = "mimalloc",
        not(feature = "mimalloc-v3"),
        not(feature = "snmalloc"),
        not(miri)
    ))]
    #[test]
    fn global_alloc_uses_rounded_bins() {
        use libmimalloc_sys as ffi;
        use std::alloc::{GlobalAlloc, Layout};
        let a = super::ReussirGlobalAlloc;
        let mut live = Vec::new();
        for round in 0..4 {
            for size in (1..=1024usize).chain([4097, 9000, 40_000]) {
                let layout = Layout::from_size_align(size, 1 << (round % 4)).unwrap();
                unsafe {
                    let p = a.alloc(layout);
                    assert!(!p.is_null());
                    let want = ffi::mi_good_size(size.next_multiple_of(16));
                    assert_eq!(ffi::mi_usable_size(p.cast()), want, "size {size}");
                    live.push((p, layout));
                }
            }
        }
        for (p, layout) in live {
            unsafe { a.dealloc(p, layout) };
        }
    }

    /// Compare actual returned pointers with the block starts reported by
    /// mimalloc, not usable sizes (an interior pointer can have the same size).
    #[cfg(all(
        feature = "mimalloc",
        not(feature = "mimalloc-v3"),
        not(feature = "snmalloc"),
        not(miri)
    ))]
    #[test]
    fn global_alloc_returns_block_starts() {
        use libmimalloc_sys as ffi;
        use std::alloc::{GlobalAlloc, Layout};
        use std::ffi::c_void;

        struct Seen {
            pointers: Vec<usize>,
            found: Vec<bool>,
        }
        unsafe extern "C" fn visit(
            _heap: *const ffi::mi_heap_t,
            _area: *const ffi::mi_heap_area_t,
            block: *mut c_void,
            _size: usize,
            arg: *mut c_void,
        ) -> bool {
            if !block.is_null() {
                let seen = unsafe { &mut *arg.cast::<Seen>() };
                if let Ok(index) = seen.pointers.binary_search(&(block as usize)) {
                    seen.found[index] = true;
                }
            }
            true
        }

        let a = super::ReussirGlobalAlloc;
        let mut live = Vec::new();
        for _ in 0..16 {
            for size in 1..=64 {
                let layout = Layout::from_size_align(size, 8).unwrap();
                let p = unsafe { a.alloc(layout) };
                assert!(!p.is_null());
                live.push((p, layout));
            }
        }
        let mut seen = Seen {
            pointers: live.iter().map(|(p, _)| *p as usize).collect(),
            found: vec![false; live.len()],
        };
        seen.pointers.sort_unstable();
        // The test's live allocations belong to this thread's default heap.
        let visited = unsafe {
            ffi::mi_heap_visit_blocks(
                ffi::mi_heap_get_default(),
                true,
                Some(visit),
                (&mut seen as *mut Seen).cast(),
            )
        };
        let missing = seen.found.iter().filter(|&&found| !found).count();
        for (p, layout) in live {
            unsafe { a.dealloc(p, layout) };
        }
        assert!(visited);
        assert_eq!(missing, 0, "allocations not found at block starts");
    }

    /// snmalloc must have the size classes of `allocatorBinSize` in
    /// include/Reussir/Support/AllocatorBinModel.h, with a minimum of 16
    /// bytes. TokenReuse uses that model to pair blocks of one size class.
    /// A failure shows that the build lost `SNMALLOC_MIN_ALLOC_STEP_SIZE=8`.
    #[cfg(all(feature = "snmalloc", not(miri)))]
    #[test]
    fn snmalloc_size_classes_match_bin_model() {
        fn bin_size(size: usize) -> usize {
            if size <= 64 {
                return size.next_multiple_of(8);
            }
            size.next_multiple_of(size.next_power_of_two() / 8)
        }
        for size in 1..=1024usize {
            unsafe {
                let p = super::backend::alloc(8, size);
                assert!(!p.is_null());
                let usable = snmalloc_sys::sn_rust_usable_size(p.cast());
                assert_eq!(usable, bin_size(size.max(16)), "size {size}");
                super::backend::free(p);
            }
        }
    }

    /// The unsized entry points: free and realloc recover the block from the
    /// pointer alone. Again no content assertion — only that the resized
    /// block is valid and pointer-only-freeable.
    #[test]
    fn unsized_abi_roundtrip() {
        unsafe {
            let p = super::__reussir_allocate(8, 16);
            assert!(!p.is_null());
            let q = super::__reussir_realloc_unsized(p, 8, 32);
            assert!(!q.is_null());
            q.cast::<u64>().write(0xDEAD_BEEF_u64);
            super::__reussir_dealloc_unsized(q);
        }
    }
}
