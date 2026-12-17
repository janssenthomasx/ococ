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
#include <termios.h>
#include <unistd.h>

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

/* glibc 2.35 (Ubuntu 22.04) compatibility for binaries built on
   newer glibc (the build host is Ubuntu 24.04, glibc 2.39).

   Only two dynamic symbols in the whole binary required more than
   GLIBC_2.35, both pulled in by the OCaml runtime (libasmrun.a,
   compiled on the build host), not by our code:

   - fmod@GLIBC_2.38: glibc 2.38 made a new fmod the default
     version. Define fmod locally and forward via dlsym to the
     host libm (fmod is exact, every version bit-identical).
   - __isoc23_strtol@GLIBC_2.38: glibc 2.38 headers redirect
     strtol to the C23 variant (0b-prefixed input in base 0).
     Provide it locally on top of the plain strtol that every
     glibc has, which is exactly what a native 22.04 build does.

   The next-highest requirement is hypot@GLIBC_2.35, so with these
   two handled the binary runs on Ubuntu 22.04. No docker, musl,
   zig or cross toolchain needed, and nothing is bundled: the
   binary still dynamically links only libc/libm.

   Kept in pty_stubs.c because that object is always linked; a
   separate stub archive member defining only these symbols is
   not pulled by the linker (shared libc/libm satisfy the
   references first). On a build host whose runtime references
   neither, the definitions are harmless. */

#if defined(__linux__) && defined(__GLIBC__)

#include <stdlib.h>

extern long ocaml_opencode_strtol(const char *, char **, int)
    __asm__("strtol");

long __isoc23_strtol(const char *nptr, char **endptr, int base)
{
    return ocaml_opencode_strtol(nptr, endptr, base);
}

/* Defining fmod here satisfies the runtime reference locally, so
   no fmod@GLIBC_2.38 dynamic reference remains; forward to libm's
   fmod (whatever version the host has) via dlsym. A .symver pin
   does not work: it only versions references from the same object,
   and the referencing object is the prebuilt OCaml runtime. */
#include <dlfcn.h>
#include <pthread.h>

static double (*ocaml_opencode_real_fmod)(double, double);
static pthread_once_t ocaml_opencode_fmod_once = PTHREAD_ONCE_INIT;

static void ocaml_opencode_resolve_fmod(void)
{
    *(void **)(&ocaml_opencode_real_fmod) = dlsym(RTLD_NEXT, "fmod");
}

double fmod(double x, double y)
{
    pthread_once(&ocaml_opencode_fmod_once, ocaml_opencode_resolve_fmod);
    return ocaml_opencode_real_fmod(x, y);
}

#endif
