/* unsetenv stub: OCaml 4.14's Unix has no unsetenv, but
   the sqrequest differential must distinguish an unset
   PATH from PATH="" (path_dirs_of differs). */
#include <stdlib.h>
#include <caml/mlvalues.h>

CAMLprim value sq_unsetenv(value s) {
  unsetenv(String_val(s));
  return Val_unit;
}
