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
