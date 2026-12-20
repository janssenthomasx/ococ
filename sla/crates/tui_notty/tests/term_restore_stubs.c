/* Scripted face for the term_restore C externals
   (lib/term_stubs.c in the real build): appends each call
   to the file named by TN_RESTORE_LOG ("install <seq>" /
   "active true|false", sequence bytes raw), mirroring the
   SLA TnHost restore_log. TN_RESTORE_FAIL=install|active|both
   raises Failure instead, modeling the catch-all handlers
   in install_term_restore/create_term. */
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/fail.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static FILE *restore_log(void) {
  const char *path = getenv("TN_RESTORE_LOG");
  if (!path) return NULL;
  return fopen(path, "a");
}

CAMLprim value ocaml_term_restore_install(value seq) {
  CAMLparam1(seq);
  const char *fail = getenv("TN_RESTORE_FAIL");
  FILE *log = restore_log();
  if (log) {
    fputs("install ", log);
    fwrite(String_val(seq), 1, caml_string_length(seq), log);
    fputc('\n', log);
    fclose(log);
  }
  if (fail && (strcmp(fail, "install") == 0 || strcmp(fail, "both") == 0))
    caml_failwith("term_restore_install");
  CAMLreturn(Val_unit);
}

CAMLprim value ocaml_term_restore_set_active(value active) {
  CAMLparam1(active);
  const char *fail = getenv("TN_RESTORE_FAIL");
  FILE *log = restore_log();
  if (log) {
    fprintf(log, "active %s\n", Bool_val(active) ? "true" : "false");
    fclose(log);
  }
  if (fail && (strcmp(fail, "active") == 0 || strcmp(fail, "both") == 0))
    caml_failwith("term_restore_set_active");
  CAMLreturn(Val_unit);
}
