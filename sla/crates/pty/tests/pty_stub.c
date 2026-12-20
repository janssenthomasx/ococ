/* Scripted pty host stub for the pty differential oracle.
   Implements ocaml_pty_spawn / ocaml_pty_resize (pty.ml),
   ocaml_unsetenv, and ocaml_uname_field (shell_select.ml).
   Child processes run scripted step lists read from
   $PTY_STUB_DIR/scripts/<escaped argv key>; spawn/resize/input
   effects are logged under $PTY_STUB_DIR for the harness. */

#define _GNU_SOURCE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/unixsupport.h>
#include <errno.h>
#include <fcntl.h>
#include <pty.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <termios.h>
#include <unistd.h>

extern char **environ;

static const char *stub_dir(void) {
  const char *d = getenv("PTY_STUB_DIR");
  return d ? d : "/tmp/pty-stub";
}

/* fd -> pid table for resize logging. */
#define MAX_FD_MAP 4096
static int fd_pid[MAX_FD_MAP];

static void log_append(const char *name, const char *text) {
  char path[4096];
  snprintf(path, sizeof path, "%s/%s", stub_dir(), name);
  int fd = open(path, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0644);
  if (fd < 0) return;
  size_t len = strlen(text);
  ssize_t w = write(fd, text, len);
  (void)w;
  close(fd);
}

static void input_append(pid_t pid, const char *data, size_t len) {
  char name[64];
  snprintf(name, sizeof name, "input.%d", (int)pid);
  char path[4096];
  snprintf(path, sizeof path, "%s/%s", stub_dir(), name);
  int fd = open(path, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0644);
  if (fd < 0) return;
  ssize_t w = write(fd, data, len);
  (void)w;
  close(fd);
}

/* Join argv/env elements with \x1f into buf (truncating safely). */
static void join_fields(value arr, char *buf, size_t cap) {
  size_t pos = 0;
  buf[0] = '\0';
  mlsize_t n = Wosize_val(arr);
  for (mlsize_t i = 0; i < n; i++) {
    const char *s = String_val(Field(arr, i));
    size_t sl = strlen(s);
    if (i > 0 && pos + 1 < cap) buf[pos++] = '\x1f';
    if (pos + sl >= cap) sl = cap - pos - 1;
    memcpy(buf + pos, s, sl);
    pos += sl;
    buf[pos] = '\0';
  }
}

static void escape_key(const char *key, char *out, size_t cap) {
  static const char *hex = "0123456789ABCDEF";
  size_t pos = 0;
  for (const unsigned char *p = (const unsigned char *)key; *p; p++) {
    unsigned char c = *p;
    int safe = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') ||
               (c >= '0' && c <= '9') || c == '.' || c == '_' || c == '-';
    if (safe) {
      if (pos + 1 >= cap) break;
      out[pos++] = (char)c;
    } else {
      if (pos + 3 >= cap) break;
      out[pos++] = '%';
      out[pos++] = hex[c >> 4];
      out[pos++] = hex[c & 15];
    }
  }
  out[pos] = '\0';
}

static char *read_file(const char *path, size_t *len_out) {
  int fd = open(path, O_RDONLY | O_CLOEXEC);
  if (fd < 0) return NULL;
  size_t cap = 65536, len = 0;
  char *buf = malloc(cap);
  for (;;) {
    if (len + 8192 >= cap) { cap *= 2; buf = realloc(buf, cap); }
    ssize_t r = read(fd, buf + len, cap - len - 1);
    if (r < 0) { if (errno == EINTR) continue; break; }
    if (r == 0) break;
    len += (size_t)r;
  }
  close(fd);
  buf[len] = '\0';
  *len_out = len;
  return buf;
}

static int errno_of_name(const char *name) {
  struct { const char *name; int err; } table[] = {
    {"ENOENT", ENOENT}, {"EACCES", EACCES}, {"ENOTDIR", ENOTDIR},
    {"EISDIR", EISDIR}, {"ENOMEM", ENOMEM}, {"EMFILE", EMFILE},
    {"ENFILE", ENFILE}, {"EAGAIN", EAGAIN}, {"EINVAL", EINVAL},
    {"EPERM", EPERM}, {"EIO", EIO}, {"ENOSPC", ENOSPC},
    {NULL, 0}};
  for (int i = 0; table[i].name; i++)
    if (strcmp(name, table[i].name) == 0) return table[i].err;
  return ENOENT;
}

static int signo_of_placeholder(int ph) {
  switch (ph) {
    case -1: return SIGABRT; case -2: return SIGALRM;
    case -3: return SIGFPE; case -4: return SIGHUP;
    case -5: return SIGILL; case -6: return SIGINT;
    case -7: return SIGKILL; case -8: return SIGPIPE;
    case -9: return SIGQUIT; case -10: return SIGSEGV;
    case -11: return SIGTERM; case -12: return SIGUSR1;
    case -13: return SIGUSR2; case -14: return SIGCHLD;
    case -15: return SIGCONT; case -16: return SIGSTOP;
    case -17: return SIGTSTP; case -18: return SIGTTIN;
    case -19: return SIGTTOU; case -20: return SIGVTALRM;
    case -21: return SIGPROF; case -22: return SIGBUS;
    case -23: return SIGPOLL; case -24: return SIGSYS;
    case -25: return SIGTRAP; case -26: return SIGURG;
    case -27: return SIGXCPU; case -28: return SIGXFSZ;
    default: return SIGTERM;
  }
}

static const char b64tab[] =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

static size_t b64_decode(const char *s, char *out) {
  size_t o = 0;
  int acc = 0, bits = 0;
  for (const char *p = s; *p; p++) {
    if (*p == '=' || *p == '\n' || *p == '\r' || *p == ' ') continue;
    const char *q = strchr(b64tab, *p);
    if (!q) break;
    acc = (acc << 6) | (int)(q - b64tab);
    bits += 6;
    if (bits >= 8) {
      bits -= 8;
      out[o++] = (char)((acc >> bits) & 0xff);
      acc &= (1 << bits) - 1;
    }
  }
  return o;
}

static void write_all_fd(int fd, const char *data, size_t len) {
  size_t off = 0;
  while (off < len) {
    ssize_t w = write(fd, data + off, len - off);
    if (w < 0) { if (errno == EINTR) continue; return; }
    off += (size_t)w;
  }
}

/* Run script steps in the child. Never returns. */
static void run_script(const char *script, pid_t self) {
  if (!script) {
    /* No script: hang, recording input. */
    char buf[65536];
    for (;;) {
      ssize_t r = read(0, buf, sizeof buf);
      if (r > 0) input_append(self, buf, (size_t)r);
      else if (r < 0 && errno == EINTR) continue;
      else pause();
    }
  }
  char *copy = strdup(script);
  char *save = NULL;
  for (char *line = strtok_r(copy, "\n", &save); line;
       line = strtok_r(NULL, "\n", &save)) {
    if (strncmp(line, "EMIT ", 5) == 0) {
      size_t cap = strlen(line) + 3;
      char *data = malloc(cap);
      size_t n = b64_decode(line + 5, data);
      write_all_fd(1, data, n);
      free(data);
      usleep(30000);
    } else if (strcmp(line, "ACK") == 0) {
      char c;
      ssize_t r;
      do { r = read(0, &c, 1); } while (r < 0 && errno == EINTR);
      if (r == 1) input_append(self, &c, 1);
      usleep(10000);
    } else if (strcmp(line, "READAVAIL") == 0) {
      int flags = fcntl(0, F_GETFL);
      fcntl(0, F_SETFL, flags | O_NONBLOCK);
      char buf[65536];
      ssize_t r = read(0, buf, sizeof buf);
      if (r > 0) input_append(self, buf, (size_t)r);
      fcntl(0, F_SETFL, flags);
      usleep(10000);
    } else if (strncmp(line, "READN ", 6) == 0) {
      long want = atol(line + 6);
      char buf[65536];
      long got = 0;
      while (got < want) {
        size_t chunk = (size_t)(want - got);
        if (chunk > sizeof buf) chunk = sizeof buf;
        ssize_t r = read(0, buf, chunk);
        if (r > 0) { input_append(self, buf, (size_t)r); got += r; }
        else if (r < 0 && errno == EINTR) continue;
        else break;
      }
      usleep(10000);
    } else if (strcmp(line, "HANG") == 0) {
      char buf[65536];
      for (;;) {
        ssize_t r = read(0, buf, sizeof buf);
        if (r > 0) input_append(self, buf, (size_t)r);
        else if (r < 0 && errno == EINTR) continue;
        else pause();
      }
    } else if (strcmp(line, "CLOSE") == 0) {
      close(1);
      close(2);
      usleep(10000);
    } else if (strncmp(line, "EXIT ", 5) == 0) {
      _exit(atoi(line + 5));
    } else if (strncmp(line, "SIGNAL ", 7) == 0) {
      int sig = signo_of_placeholder(atoi(line + 7));
      signal(sig, SIG_DFL);
      raise(sig);
      _exit(128);
    } else if (strncmp(line, "FG ", 3) == 0) {
      const char *prog = line + 3;
      pid_t g = fork();
      if (g == 0) {
        signal(SIGTTOU, SIG_IGN);
        setpgid(0, 0);
        tcsetpgrp(0, getpgrp());
        const char *base = strrchr(prog, '/');
        base = base ? base + 1 : prog;
        if (strcmp(base, "sleep") == 0) execl(prog, prog, "30", (char *)NULL);
        else execl(prog, prog, (char *)NULL);
        _exit(127);
      }
      usleep(30000);
    } else if (strcmp(line, "NOREAD") == 0) {
      sleep(10);
    }
  }
  /* Script exhausted: hang. */
  for (;;) pause();
}

CAMLprim value ocaml_pty_spawn(value argv, value env, value cwd,
                               value cols, value rows) {
  CAMLparam5(argv, env, cwd, cols, rows);
  CAMLlocal1(result);
  int ncols = Int_val(cols);
  int nrows = Int_val(rows);
  char key[8192], ekey[8192], argv_joined[8192], env_joined[16384];
  join_fields(argv, key, sizeof key);
  strcpy(argv_joined, key);
  join_fields(env, env_joined, sizeof env_joined);
  escape_key(key, ekey, sizeof ekey);
  char script_path[4096];
  snprintf(script_path, sizeof script_path, "%s/scripts/%s", stub_dir(), ekey);
  size_t script_len = 0;
  char *script = read_file(script_path, &script_len);
  const char *cwd_s = String_val(cwd);
  if (script && strncmp(script, "SPAWNERR ", 9) == 0) {
    char errname[64];
    sscanf(script + 9, "%63s", errname);
    char line[32768];
    snprintf(line, sizeof line,
             "SPAWNFAIL cols=%d rows=%d cwd=%s argv=%s env=%s err=%s\n",
             ncols, nrows, cwd_s, argv_joined, env_joined, errname);
    log_append("spawn.log", line);
    int err = errno_of_name(errname);
    free(script);
    errno = err;
    uerror("forkpty", Nothing);
  }
  struct winsize ws;
  memset(&ws, 0, sizeof ws);
  ws.ws_col = (unsigned short)ncols;
  ws.ws_row = (unsigned short)nrows;
  int master = -1, slave = -1;
  if (openpty(&master, &slave, NULL, NULL, &ws) < 0)
    uerror("forkpty", Nothing);
  /* Copy env entries for the child. */
  mlsize_t nenv = Wosize_val(env);
  char **env_copy = malloc(sizeof(char *) * (nenv + 1));
  for (mlsize_t i = 0; i < nenv; i++)
    env_copy[i] = strdup(String_val(Field(env, i)));
  env_copy[nenv] = NULL;
  char *cwd_copy = strdup(cwd_s);
  int syncpipe[2];
  if (pipe(syncpipe) < 0) uerror("forkpty", Nothing);
  pid_t pid = fork();
  if (pid < 0) uerror("forkpty", Nothing);
  if (pid == 0) {
    close(master);
    close(syncpipe[0]);
    setsid();
    ioctl(slave, TIOCSCTTY, 0);
    { char b = 'R'; ssize_t wr = write(syncpipe[1], &b, 1); (void)wr; }
    close(syncpipe[1]);
    struct termios tio;
    if (tcgetattr(slave, &tio) == 0) {
      cfmakeraw(&tio);
      tcsetattr(slave, TCSANOW, &tio);
    }
    if (chdir(cwd_copy) < 0) _exit(126);
    dup2(slave, 0);
    dup2(slave, 1);
    dup2(slave, 2);
    if (slave > 2) close(slave);
    environ = env_copy;
    run_script(script, getpid());
    _exit(0);
  }
  close(slave);
  close(syncpipe[1]);
  { char b; ssize_t rd = read(syncpipe[0], &b, 1); (void)rd; }
  close(syncpipe[0]);
  int flags = fcntl(master, F_GETFL);
  fcntl(master, F_SETFL, flags | O_NONBLOCK);
  fcntl(master, F_SETFD, FD_CLOEXEC);
  if (master < MAX_FD_MAP) fd_pid[master] = (int)pid;
  char line[32768];
  snprintf(line, sizeof line,
           "SPAWN pid=%d cols=%d rows=%d cwd=%s argv=%s env=%s\n",
           (int)pid, ncols, nrows, cwd_copy, argv_joined, env_joined);
  log_append("spawn.log", line);
  result = caml_alloc_tuple(2);
  Store_field(result, 0, Val_int((int)pid));
  Store_field(result, 1, Val_int(master));
  CAMLreturn(result);
}

CAMLprim value ocaml_pty_resize(value fd, value cols, value rows) {
  CAMLparam3(fd, cols, rows);
  int f = Int_val(fd);
  struct winsize ws;
  memset(&ws, 0, sizeof ws);
  ws.ws_col = (unsigned short)Int_val(cols);
  ws.ws_row = (unsigned short)Int_val(rows);
  ioctl(f, TIOCSWINSZ, &ws);
  char line[128];
  int pid = (f < MAX_FD_MAP) ? fd_pid[f] : 0;
  snprintf(line, sizeof line, "RESIZE pid=%d %dx%d\n", pid,
           Int_val(cols), Int_val(rows));
  log_append("resize.log", line);
  CAMLreturn(Val_unit);
}

CAMLprim value ocaml_unsetenv(value name) {
  CAMLparam1(name);
  unsetenv(String_val(name));
  CAMLreturn(Val_unit);
}

CAMLprim value ocaml_ignore_sigpipe(value unit) {
  signal(SIGPIPE, SIG_IGN);
  return Val_unit;
}

CAMLprim value ocaml_uname_field(value idx) {
  CAMLparam1(idx);
  CAMLlocal1(result);
  result = caml_copy_string(Int_val(idx) == 0 ? "Linux" : "");
  CAMLreturn(result);
}
