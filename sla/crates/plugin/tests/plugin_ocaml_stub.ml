(* Mirror stub for lib/plugin_ocaml.ml: the closure
   lib/plugin.ml reaches (is_executable_file), extracted
   verbatim. The full Plugin_ocaml module carries the
   OCaml plugin entry conventions; plugin.ml only needs
   the executable probe for discovery. *)

let is_executable_file path =
  try
    (Unix.stat path).Unix.st_kind = Unix.S_REG
    && (Unix.access path [ Unix.X_OK ]; true)
  with Unix.Unix_error _ -> false
