/* Native PTY spawn/resize for the OCaml replica.
   Mirrors the bun-pty / @lydell/node-pty surface the original uses
   (packages/core/src/pty/pty.bun.ts, pty.node.ts): spawn(file, args,
   {name, cols, rows, cwd, env}) returning pid + master fd, and
   resize(cols, rows). forkpty gives the child a controlling
   terminal in its own session, exactly like the native bindings. */
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>
#include <errno.h>
#include <fcntl.h>
#include <pty.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#ifndef _WIN32
#include <sys/utsname.h>
#endif
#include <termios.h>
#include <unistd.h>
#include <dlfcn.h>

extern char **environ;

/* argv/env are OCaml string arrays (argv includes argv[0]); the
   returned pair is (pid, master_fd). On exec/chdir failure the child
   exits 127 after writing nothing, matching a failed spawn surfacing
   as an immediately-exited terminal; pre-fork failures raise
   Unix_error. */
CAMLprim value ocaml_pty_spawn(value argv, value env, value cwd,
                               value cols, value rows) {
  CAMLparam5(argv, env, cwd, cols, rows);
  CAMLlocal1(result);
  int argc = Wosize_val(argv);
  int envc = Wosize_val(env);
  char **cargv = malloc(sizeof(char *) * (argc + 1));
  char **cenv = malloc(sizeof(char *) * (envc + 1));
  if (!cargv || !cenv) caml_failwith("pty spawn: out of memory");
  for (int i = 0; i < argc; i++) cargv[i] = strdup(String_val(Field(argv, i)));
  cargv[argc] = NULL;
  for (int i = 0; i < envc; i++) cenv[i] = strdup(String_val(Field(env, i)));
  cenv[envc] = NULL;
  char *ccwd = strdup(String_val(cwd));
  struct winsize ws;
  memset(&ws, 0, sizeof(ws));
  ws.ws_col = (unsigned short)Int_val(cols);
  ws.ws_row = (unsigned short)Int_val(rows);
  int master = -1;
  pid_t pid = forkpty(&master, NULL, NULL, &ws);
  if (pid < 0) {
    int err = errno;
    for (int i = 0; i < argc; i++) free(cargv[i]);
    for (int i = 0; i < envc; i++) free(cenv[i]);
    free(cargv);
    free(cenv);
    free(ccwd);
    unix_error(err, "pty_spawn", Nothing);
  }
  if (pid == 0) {
    /* Child: controlling terminal is stdin/stdout/stderr. */
    signal(SIGPIPE, SIG_DFL);
    if (ccwd[0] != '\0' && chdir(ccwd) != 0) _exit(127);
    environ = cenv;
    execvp(cargv[0], cargv);
    _exit(127);
  }
  /* Master is parent-only: close-on-exec so a concurrent spawn
     cannot inherit it and hold the terminal open past close.
     (OCaml also sets it, but only after this returns.) */
  fcntl(master, F_SETFD, FD_CLOEXEC);
  for (int i = 0; i < argc; i++) free(cargv[i]);
  for (int i = 0; i < envc; i++) free(cenv[i]);
  free(cargv);
  free(cenv);
  free(ccwd);
  result = caml_alloc_tuple(2);
  Store_field(result, 0, Val_int(pid));
  Store_field(result, 1, Val_int(master));
  CAMLreturn(result);
}

CAMLprim value ocaml_pty_resize(value fd, value cols, value rows) {
  CAMLparam3(fd, cols, rows);
  struct winsize ws;
  memset(&ws, 0, sizeof(ws));
  ws.ws_col = (unsigned short)Int_val(cols);
  ws.ws_row = (unsigned short)Int_val(rows);
  if (ioctl(Int_val(fd), TIOCSWINSZ, &ws) != 0)
    unix_error(errno, "pty_resize", Nothing);
  CAMLreturn(Val_unit);
}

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

/* OCaml 4.14 Unix has no unsetenv; index.ts deletes
   OSC7577_TOKEN so it never reaches children. */
CAMLprim value ocaml_unsetenv(value name) {
  CAMLparam1(name);
  unsetenv(String_val(name));
  CAMLreturn(Val_unit);
}

/* uname(2) field without forking /bin/sh -c uname at startup:
   0=sysname 1=machine 2=release, "" on failure. */
CAMLprim value ocaml_uname_field(value which) {
  CAMLparam1(which);
#if defined(_WIN32)
  (void)which;
  CAMLreturn(caml_copy_string(""));
#else
  struct utsname uts;
  const char *field = "";
  if (uname(&uts) == 0) {
    switch (Int_val(which)) {
    case 0: field = uts.sysname; break;
    case 1: field = uts.machine; break;
    case 2: field = uts.release; break;
    default: break;
    }
  }
  CAMLreturn(caml_copy_string(field));
#endif
}
