/* C stubs for Tui_notty's term-restore externals: record calls
   to the file named by TN_CLOG; TN_CFAIL=install|active makes
   the named call raise Failure, exercising the OCaml-side
   try/with guards. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/fail.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <pty.h>
#include <unistd.h>

static void clog_escaped(const char *s, long len) {
  const char *path = getenv("TN_CLOG");
  FILE *f;
  long i;
  if (!path) return;
  f = fopen(path, "a");
  if (!f) return;
  for (i = 0; i < len; i++) {
    unsigned char c = (unsigned char)s[i];
    if (c == '\\') fputs("\\\\", f);
    else if (c >= 0x20 && c < 0x7f) fputc(c, f);
    else fprintf(f, "\\x%02x", c);
  }
  fputc('\n', f);
  fclose(f);
}

static int should_fail(const char *which) {
  const char *mode = getenv("TN_CFAIL");
  return mode && strcmp(mode, which) == 0;
}

CAMLprim value ocaml_term_restore_install(value seq) {
  char buf[64];
  if (should_fail("install")) caml_failwith("c install fail");
  snprintf(buf, sizeof(buf), "install:");
  {
    const char *path = getenv("TN_CLOG");
    if (path) {
      FILE *f = fopen(path, "a");
      if (f) { fputs(buf, f); fclose(f); }
    }
  }
  clog_escaped(String_val(seq), caml_string_length(seq));
  return Val_unit;
}

CAMLprim value ocaml_term_restore_set_active(value active) {
  char buf[64];
  if (should_fail("active")) caml_failwith("c active fail");
  snprintf(buf, sizeof(buf), "active:%d", Bool_val(active) ? 1 : 0);
  clog_escaped(buf, (long)strlen(buf));
  return Val_unit;
}

CAMLprim value ocaml_openpty(value unit) {
  int master, slave;
  value pair;
  (void)unit;
  if (openpty(&master, &slave, NULL, NULL, NULL) != 0)
    caml_failwith("openpty failed");
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, Val_int(master));
  Store_field(pair, 1, Val_int(slave));
  return pair;
}
