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

/* Drop this process's page-table entries for executable file
   mappings (the binary's text segment, which also holds rodata and
   the .rela.dyn of a PIE --
   ~7 MB read once by ld.so at exec -- and shared libraries' text).
   Those pages are clean copies of the file: dropping them is what
   kernel reclaim would do under pressure, the next touch refaults
   them from the page cache (a minor fault). Writable mappings are
   never touched (MADV_DONTNEED would discard private
   modifications). Returns the bytes advised. Linux only. */
#if defined(__linux__)
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>
#endif

CAMLprim value ocaml_opencode_trim_file_text(value unit) {
  (void)unit;
#if defined(__linux__)
  FILE *f = fopen("/proc/self/maps", "r");
  if (f == NULL) return Val_long(0);
  char line[4096];
  long total = 0;
  while (fgets(line, sizeof line, f) != NULL) {
    unsigned long lo, hi, off;
    char perms[8];
    unsigned int major, minor;
    unsigned long inode;
    int path_at = 0;
    if (sscanf(line, "%lx-%lx %7s %lx %x:%x %lu %n", &lo, &hi, perms, &off,
               &major, &minor, &inode, &path_at) < 7)
      continue;
    /* r-xp only: a read-only non-executable mapping can be a RELRO
       region whose pages were relocated (private, dirty) before
       mprotect; executable mappings are never written */
    if (inode == 0 || strcmp(perms, "r-xp") != 0) continue;
    if (line[path_at] != '/') continue;
    if (madvise((void *)lo, hi - lo, MADV_DONTNEED) == 0) total += (long)(hi - lo);
  }
  fclose(f);
  return Val_long(total);
#else
  return Val_long(0);
#endif
}

/* The binary's own private file mappings that are not executable
   (.data, .rodata/.data.rel.ro and, non-PIE, the static OCaml data):
   drop only the pages that are still clean file pages -- present and
   reported file-backed by /proc/self/pagemap (bit 61). A page this
   process ever wrote is an anonymous COW copy (bit 61 clear) and is
   left alone. Runs with the OCaml runtime lock held, so no OCaml
   thread writes in between; a never-written page of the binary that
   a C thread outside the runtime would write in the microseconds
   between the pagemap read and the madvise is the only window.
   Returns the bytes dropped. Linux only. */
#if defined(__linux__)
#include <fcntl.h>
#include <stdint.h>
#include <unistd.h>
#endif

CAMLprim value ocaml_opencode_trim_file_data(value unit) {
  (void)unit;
#if defined(__linux__)
  char exe[4096];
  ssize_t exe_len = readlink("/proc/self/exe", exe, sizeof exe - 1);
  if (exe_len <= 0) return Val_long(0);
  exe[exe_len] = '\0';
  FILE *f = fopen("/proc/self/maps", "r");
  if (f == NULL) return Val_long(0);
  int pm = open("/proc/self/pagemap", O_RDONLY);
  if (pm < 0) {
    fclose(f);
    return Val_long(0);
  }
  long page = sysconf(_SC_PAGESIZE);
  char line[4096 + 256];
  long total = 0;
  uint64_t ent[512];
  while (fgets(line, sizeof line, f) != NULL) {
    unsigned long lo, hi, off;
    char perms[8];
    unsigned int major, minor;
    unsigned long inode;
    int path_at = 0;
    if (sscanf(line, "%lx-%lx %7s %lx %x:%x %lu %n", &lo, &hi, perms, &off,
               &major, &minor, &inode, &path_at) < 7)
      continue;
    if (inode == 0 || perms[3] != 'p' || perms[2] == 'x') continue;
    char *path = line + path_at;
    size_t pl = strlen(path);
    while (pl > 0 && (path[pl - 1] == '\n' || path[pl - 1] == ' ')) path[--pl] = '\0';
    if (strcmp(path, exe) != 0) continue;
    unsigned long run_lo = 0, a = lo;
    while (a < hi) {
      unsigned long n = (hi - a) / (unsigned long)page;
      if (n > 512) n = 512;
      off_t at = (off_t)(a / (unsigned long)page) * 8;
      ssize_t got = pread(pm, ent, n * 8, at);
      if (got <= 0) break;
      n = (unsigned long)got / 8;
      for (unsigned long i = 0; i < n; i++, a += (unsigned long)page) {
        int clean_file = (ent[i] >> 63) & 1 && (ent[i] >> 61) & 1;
        if (clean_file) {
          if (run_lo == 0) run_lo = a;
        } else if (run_lo != 0) {
          if (madvise((void *)run_lo, a - run_lo, MADV_DONTNEED) == 0)
            total += (long)(a - run_lo);
          run_lo = 0;
        }
      }
    }
    if (run_lo != 0 && a > run_lo) {
      if (madvise((void *)run_lo, a - run_lo, MADV_DONTNEED) == 0)
        total += (long)(a - run_lo);
    }
  }
  close(pm);
  fclose(f);
  return Val_long(total);
#else
  return Val_long(0);
#endif
}
