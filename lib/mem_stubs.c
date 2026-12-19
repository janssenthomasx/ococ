/* glibc malloc tuning for low-memory hosts (see Gc_policy).

   The OCaml 4.14 major heap grows in chunks that the runtime gets
   from malloc. glibc's dynamic mmap threshold rises to the size of
   the largest chunk freed so far, so after the first compaction
   frees a heap chunk, later chunks land in an arena (brk or a
   per-thread 64MB arena heap) instead of their own mmap, and a
   later compaction that frees them only returns pages when they
   happen to sit at the arena top. A fixed threshold keeps every
   heap chunk in its own mapping, so freeing it unmaps it. Fewer
   arenas cap the per-thread arena reservations and the fragmented
   small-object pages they hold. */
#include <caml/mlvalues.h>
#if defined(__GLIBC__)
#include <malloc.h>
#endif

CAMLprim value ocaml_opencode_malloc_tune(value mmap_threshold,
                                          value arena_max) {
#if defined(__GLIBC__)
  if (Long_val(mmap_threshold) > 0)
    mallopt(M_MMAP_THRESHOLD, (int)Long_val(mmap_threshold));
  if (Long_val(arena_max) > 0) mallopt(M_ARENA_MAX, (int)Long_val(arena_max));
  return Val_true;
#else
  (void)mmap_threshold;
  (void)arena_max;
  return Val_false;
#endif
}

CAMLprim value ocaml_opencode_malloc_trim(value unit) {
  (void)unit;
#if defined(__GLIBC__)
  return Val_bool(malloc_trim(0));
#else
  return Val_false;
#endif
}
