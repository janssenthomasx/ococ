/* sqrequest native stubs: glibc 2.31 floor shims + dlopen-based
   brotli/zstd streaming decode.

   The shims are the same set as lib/pty_stubs.c (see there for the
   full rationale): symbols the prebuilt OCaml runtime/crt would
   otherwise reference at > GLIBC_2.31 are defined locally and
   forward to the host's real ones via dlvsym pinned at
   GLIBC_2.2.5. build.sh adds DT_NEEDED libdl/libpthread/libutil
   so <= 2.31 hosts find them, and fails the build if any
   GLIBC_ symbol above 2.31 remains.

   brotli/zstd are dlopen'ed only when a server actually sends
   those content-encodings: no DT_NEEDED on libbrotlidec/libzstd,
   so sqrequest still starts on a minimal glibc 2.31 system
   without them (that one request then fails loudly). gzip and
   deflate need no library at all: pure-OCaml inflate in
   sqrequest.ml. */

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>
#include <pty.h>
#include <stdlib.h>
#include <string.h>
#include <termios.h>
#include <unistd.h>
#include <dlfcn.h>

/* glibc 2.31 (Ubuntu 20.04 / Debian 11, the original's floor)
   compatibility for binaries built on newer glibc (build host
   Ubuntu 24.04, glibc 2.39).

   Dynamic symbols that would otherwise require > GLIBC_2.31, all
   pulled in by the prebuilt OCaml runtime / crt objects, not by
   our code:

   - fmod@GLIBC_2.38, hypot@GLIBC_2.35 (libm new defaults)
   - __isoc23_strtol@GLIBC_2.38 (C23 header redirect)
   - pthread_*, dlopen/dlclose/dlerror/dlsym, forkpty,
     __libc_start_main@GLIBC_2.34 (libpthread/libdl/libutil merged
     into libc in 2.34; on <=2.31 they live in those libraries at
     GLIBC_2.2.5)
   - pthread_sigmask@GLIBC_2.32, stat64/fstat64/lstat64@GLIBC_2.33

   A .symver pin only versions references from the same object, and
   the referencing objects are the prebuilt runtime, so each symbol
   is defined locally here and forwards to the host's real one,
   resolved with dlvsym pinned at GLIBC_2.2.5 from this object
   (the one reference we can pin; release/build.sh adds
   DT_NEEDED libdl/libpthread/libutil so <=2.31 hosts find them).
   stat64 has no 2.2.5 compat symbol left on new glibc, so the
   resolver tries a short version list. Nothing is bundled: the
   binary still dynamically links only system libraries.

   Kept in pty_stubs.c because that object is always linked; a
   separate stub archive member defining only these symbols is
   not pulled by the linker (shared libc/libm satisfy the
   references first). On a build host whose runtime references
   none of these, the definitions are harmless forwarders. */

/* x86_64 only: the 2.31 floor and the GLIBC_2.2.5 pin are x86_64
   release concerns. On aarch64 the base version is GLIBC_2.17, so
   fmod/hypot (2.17 + 2.38) resolve to NULL through the version list
   below and the first fmod call segfaults (seen in the TUI). */
#if defined(__linux__) && defined(__GLIBC__) && defined(__x86_64__)

#include <dlfcn.h>
#include <pthread.h>
#include <sys/stat.h>

/* GLIBC_2.2.5 exists only on x86_64; pinning it elsewhere
   (aarch64) breaks the link. Other architectures use the plain
   dlvsym reference and its default version. */
#if defined(__x86_64__)
extern void *ocaml_opencode_dlvsym(void *, const char *, const char *)
    __asm__("dlvsym");
__asm__(".symver dlvsym,dlvsym@GLIBC_2.2.5");
#else
#define ocaml_opencode_dlvsym dlvsym
#endif

static void *ocaml_opencode_resolve(const char *name) {
  static const char *versions[] = {"GLIBC_2.2.5", "GLIBC_2.33",
                                   "GLIBC_2.34", "GLIBC_2.35",
                                   "GLIBC_2.32", NULL};
  for (int i = 0; versions[i]; i++) {
    void *p = ocaml_opencode_dlvsym(RTLD_NEXT, name, versions[i]);
    if (p) return p;
  }
  return NULL;
}

#define OCAML_OPENCODE_SHIM(ret, name, params, args)                       \
  static ret (*ocaml_opencode_real_##name) params;                         \
  ret name params {                                                        \
    if (!ocaml_opencode_real_##name)                                       \
      ocaml_opencode_real_##name =                                         \
          (ret(*) params)ocaml_opencode_resolve(#name);                    \
    return ocaml_opencode_real_##name args;                                \
  }

OCAML_OPENCODE_SHIM(double, hypot, (double x, double y), (x, y))
OCAML_OPENCODE_SHIM(double, fmod, (double x, double y), (x, y))
OCAML_OPENCODE_SHIM(pid_t, forkpty,
                    (int *amaster, char *name, const struct termios *termp,
                     const struct winsize *winp),
                    (amaster, name, termp, winp))
OCAML_OPENCODE_SHIM(int, pthread_create,
                    (pthread_t *thread, const pthread_attr_t *attr,
                     void *(*start)(void *), void *arg),
                    (thread, attr, start, arg))
OCAML_OPENCODE_SHIM(int, pthread_join, (pthread_t thread, void **retval),
                    (thread, retval))
OCAML_OPENCODE_SHIM(int, pthread_once,
                    (pthread_once_t *once, void (*init)(void)),
                    (once, init))
OCAML_OPENCODE_SHIM(int, pthread_key_create,
                    (pthread_key_t *key, void (*destructor)(void *)),
                    (key, destructor))
OCAML_OPENCODE_SHIM(int, pthread_setspecific,
                    (pthread_key_t key, const void *value), (key, value))
OCAML_OPENCODE_SHIM(void *, pthread_getspecific, (pthread_key_t key), (key))
OCAML_OPENCODE_SHIM(int, pthread_mutexattr_init, (pthread_mutexattr_t *attr),
                    (attr))
OCAML_OPENCODE_SHIM(int, pthread_mutexattr_destroy,
                    (pthread_mutexattr_t *attr), (attr))
OCAML_OPENCODE_SHIM(int, pthread_mutexattr_settype,
                    (pthread_mutexattr_t *attr, int type), (attr, type))
OCAML_OPENCODE_SHIM(int, pthread_mutex_trylock, (pthread_mutex_t *mutex),
                    (mutex))
OCAML_OPENCODE_SHIM(int, pthread_sigmask,
                    (int how, const sigset_t *set, sigset_t *oldset),
                    (how, set, oldset))
OCAML_OPENCODE_SHIM(void *, dlopen, (const char *file, int mode), (file, mode))
OCAML_OPENCODE_SHIM(int, dlclose, (void *handle), (handle))
OCAML_OPENCODE_SHIM(char *, dlerror, (void), ())
OCAML_OPENCODE_SHIM(void *, dlsym, (void *handle, const char *name),
                    (handle, name))
OCAML_OPENCODE_SHIM(int, stat64, (const char *path, struct stat64 *buf),
                    (path, buf))
OCAML_OPENCODE_SHIM(int, fstat64, (int fd, struct stat64 *buf), (fd, buf))
OCAML_OPENCODE_SHIM(int, lstat64, (const char *path, struct stat64 *buf),
                    (path, buf))

/* crt1.o references __libc_start_main@GLIBC_2.34 on new glibc;
   define it locally and forward. Runs before constructors, so it
   resolves on first (only) call via the pinned dlvsym. */
int __libc_start_main(int (*main)(int, char **, char **), int argc,
                      char **argv, void (*init)(void), void (*fini)(void),
                      void (*rtld_fini)(void), void *stack_end) {
  typedef int (*start_main_fn)(int (*)(int, char **, char **), int, char **,
                               void (*)(void), void (*)(void),
                               void (*)(void), void *);
  start_main_fn real =
      (start_main_fn)ocaml_opencode_resolve("__libc_start_main");
  return real(main, argc, argv, init, fini, rtld_fini, stack_end);
}

extern long ocaml_opencode_strtol(const char *, char **, int)
    __asm__("strtol");

long __isoc23_strtol(const char *nptr, char **endptr, int base) {
  return ocaml_opencode_strtol(nptr, endptr, base);
}

#endif

/* ---------- brotli / zstd streaming decode via dlopen ---------- */

/* decode_dl kind read write, where read : Bytes.t -> int fills
   the buffer (0 = EOF) and write : string -> unit consumes a
   decompressed chunk. The decompression itself runs with the
   OCaml runtime released so other host-mode request threads are
   not stalled; callbacks re-acquire it. */

#define SQ_IN_SIZE 65536
#define SQ_OUT_SIZE 65536

typedef struct {
  /* Pointers to the caller's GC roots: callbacks may trigger GC
     and move the values, so never cache the values themselves. */
  value *read_fn;
  value *write_fn;
  value *in_bytes; /* Bytes.t handed to read_fn */
  value exn;       /* pending OCaml exception, if any */
  unsigned char in_buf[SQ_IN_SIZE];
  unsigned char out_buf[SQ_OUT_SIZE];
} sq_io;

/* Returns bytes read (0 = EOF), or (size_t)-1 with io->exn set.
   Runtime must be held. */
static size_t sq_fill(sq_io *io) {
  value n = caml_callback_exn(*io->read_fn, *io->in_bytes);
  if (Is_exception_result(n)) {
    io->exn = Extract_exception(n);
    return (size_t)-1;
  }
  size_t got = (size_t)Long_val(n);
  if (got > SQ_IN_SIZE) got = SQ_IN_SIZE;
  memcpy(io->in_buf, Bytes_val(*io->in_bytes), got);
  return got;
}

/* Returns 0, or -1 with io->exn set. Runtime must be held. */
static int sq_emit(sq_io *io, const unsigned char *data, size_t len) {
  if (len == 0) return 0;
  value chunk = caml_alloc_string(len);
  memcpy(Bytes_val(chunk), data, len);
  value r = caml_callback_exn(*io->write_fn, chunk);
  if (Is_exception_result(r)) {
    io->exn = Extract_exception(r);
    return -1;
  }
  return 0;
}

/* --- brotli (libbrotlidec.so.1) --- */

typedef void *(*brotli_create_fn)(void *, void *, void *);
typedef void (*brotli_destroy_fn)(void *);
typedef int (*brotli_stream_fn)(void *, size_t *, const unsigned char **,
                                size_t *, unsigned char **, size_t *);

static void sq_decode_brotli(sq_io *io) {
  void *lib = dlopen("libbrotlidec.so.1", RTLD_NOW | RTLD_LOCAL);
  if (!lib)
    caml_failwith(
        "sqrequest: brotli content-encoding but libbrotlidec.so.1 "
        "is not available on this system");
  brotli_create_fn create =
      (brotli_create_fn)dlsym(lib, "BrotliDecoderCreateInstance");
  brotli_destroy_fn destroy =
      (brotli_destroy_fn)dlsym(lib, "BrotliDecoderDestroyInstance");
  brotli_stream_fn stream =
      (brotli_stream_fn)dlsym(lib, "BrotliDecoderDecompressStream");
  if (!create || !destroy || !stream) {
    dlclose(lib);
    caml_failwith("sqrequest: libbrotlidec.so.1 missing decoder symbols");
  }
  void *state = create(NULL, NULL, NULL);
  if (!state) {
    dlclose(lib);
    caml_failwith("sqrequest: BrotliDecoderCreateInstance failed");
  }
  size_t avail_in = 0;
  const unsigned char *next_in = io->in_buf;
  int input_eof = 0;
  int result = 2; /* need more input */
  char *error = NULL;
  while (result != 1) { /* 1 = success (stream finished) */
    if (avail_in == 0 && !input_eof) {
      avail_in = sq_fill(io);
      if (avail_in == (size_t)-1) break;
      next_in = io->in_buf;
      if (avail_in == 0) input_eof = 1;
    }
    size_t avail_out = SQ_OUT_SIZE;
    unsigned char *next_out = io->out_buf;
    size_t avail_in_before = avail_in;
    caml_release_runtime_system();
    result = stream(state, &avail_in, &next_in, &avail_out, &next_out,
                    NULL);
    caml_acquire_runtime_system();
    size_t produced = SQ_OUT_SIZE - avail_out;
    if (produced > 0 && sq_emit(io, io->out_buf, produced) < 0) break;
    if (result == 0) {
      error = "sqrequest: brotli decode error";
      break;
    }
    if (result == 2 && input_eof && avail_in == avail_in_before &&
        produced == 0) {
      error = "sqrequest: truncated brotli stream";
      break;
    }
  }
  destroy(state);
  dlclose(lib);
  if (io->exn != Val_unit) caml_raise(io->exn);
  if (error) caml_failwith(error);
}

/* --- zstd (libzstd.so.1) --- */

typedef struct {
  const void *src;
  size_t size;
  size_t pos;
} sq_zstd_in;
typedef struct {
  void *dst;
  size_t size;
  size_t pos;
} sq_zstd_out;
typedef void *(*zstd_create_fn)(void);
typedef size_t (*zstd_free_fn)(void *);
typedef size_t (*zstd_stream_fn)(void *, sq_zstd_out *, sq_zstd_in *);
typedef unsigned (*zstd_iserror_fn)(size_t);
typedef const char *(*zstd_error_fn)(size_t);

static void sq_decode_zstd(sq_io *io) {
  void *lib = dlopen("libzstd.so.1", RTLD_NOW | RTLD_LOCAL);
  if (!lib)
    caml_failwith(
        "sqrequest: zstd content-encoding but libzstd.so.1 "
        "is not available on this system");
  zstd_create_fn create =
      (zstd_create_fn)dlsym(lib, "ZSTD_createDCtx");
  zstd_free_fn free_ctx = (zstd_free_fn)dlsym(lib, "ZSTD_freeDCtx");
  zstd_stream_fn stream =
      (zstd_stream_fn)dlsym(lib, "ZSTD_decompressStream");
  zstd_iserror_fn is_error =
      (zstd_iserror_fn)dlsym(lib, "ZSTD_isError");
  zstd_error_fn error_name =
      (zstd_error_fn)dlsym(lib, "ZSTD_getErrorName");
  if (!create || !free_ctx || !stream || !is_error) {
    dlclose(lib);
    caml_failwith("sqrequest: libzstd.so.1 missing decoder symbols");
  }
  void *ctx = create();
  if (!ctx) {
    dlclose(lib);
    caml_failwith("sqrequest: ZSTD_createDCtx failed");
  }
  int input_eof = 0;
  int frame_done = 0;
  char error_buf[256];
  error_buf[0] = '\0';
  while (!input_eof || !frame_done) {
    sq_zstd_in in;
    in.src = io->in_buf;
    in.pos = 0;
    in.size = input_eof ? 0 : sq_fill(io);
    if (in.size == (size_t)-1) break;
    if (in.size == 0) input_eof = 1;
    if (input_eof && in.size == 0 && frame_done) break;
    while (in.pos < in.size || (input_eof && !frame_done)) {
      sq_zstd_out out;
      out.dst = io->out_buf;
      out.size = SQ_OUT_SIZE;
      out.pos = 0;
      caml_release_runtime_system();
      size_t ret = stream(ctx, &out, &in);
      caml_acquire_runtime_system();
      if (out.pos > 0 && sq_emit(io, io->out_buf, out.pos) < 0)
        goto done;
      if (is_error(ret)) {
        snprintf(error_buf, sizeof(error_buf),
                 "sqrequest: zstd decode error: %s",
                 error_name ? error_name(ret) : "unknown");
        goto done;
      }
      frame_done = (ret == 0);
      if (input_eof && in.pos >= in.size && !frame_done &&
          out.pos == 0) {
        snprintf(error_buf, sizeof(error_buf),
                 "sqrequest: truncated zstd stream");
        goto done;
      }
      if (in.pos >= in.size) break;
    }
  }
done:
  free_ctx(ctx);
  dlclose(lib);
  if (io->exn != Val_unit) caml_raise(io->exn);
  if (error_buf[0]) caml_failwith(error_buf);
}

CAMLprim value sq_decode_dl(value kind, value read_fn, value write_fn) {
  CAMLparam3(kind, read_fn, write_fn);
  CAMLlocal1(in_bytes);
  in_bytes = caml_alloc_string(SQ_IN_SIZE);
  sq_io io;
  io.read_fn = &read_fn;
  io.write_fn = &write_fn;
  io.in_bytes = &in_bytes;
  io.exn = Val_unit;
  if (strcmp(String_val(kind), "br") == 0)
    sq_decode_brotli(&io);
  else if (strcmp(String_val(kind), "zstd") == 0)
    sq_decode_zstd(&io);
  else
    caml_failwith("sqrequest: unknown dl decoder kind");
  CAMLreturn(Val_unit);
}


/* --mem tiers (sqrequest.ml tune_gc): heap chunks in their own
   mmap (a compaction that frees one unmaps it) and one malloc
   arena instead of one per worker thread; malloc_trim after a
   compaction; executable file pages dropped (see below). */
#if defined(__GLIBC__)
#include <malloc.h>
#endif
CAMLprim value sq_malloc_tune(value unit) {
  (void)unit;
#if defined(__GLIBC__)
  mallopt(M_MMAP_THRESHOLD, 128 * 1024);
  mallopt(M_ARENA_MAX, 1);
#endif
  return Val_unit;
}

CAMLprim value sq_malloc_trim(value unit) {
  (void)unit;
#if defined(__GLIBC__)
  malloc_trim(0);
#endif
  return Val_unit;
}

/* executable file mappings only (same as lib/mem_stubs.c) */
#if defined(__linux__)
#include <stdio.h>
#include <string.h>
#include <sys/mman.h>
#endif

CAMLprim value sq_trim_file_text(value unit) {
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
