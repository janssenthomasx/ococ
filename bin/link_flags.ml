(* OCC_NO_PIE=1 links occ as a position-dependent executable: no
   7 MB .rela.dyn to apply at exec, no ~8 MB of .data dirtied by
   relocation (static OCaml data is full of pointers). Low-memory
   release builds; the default stays PIE. *)
let () =
  match Sys.getenv_opt "OCC_NO_PIE" with
  | Some ("1" | "true" | "yes") -> print_string "(-ccopt -no-pie)"
  | _ -> print_string "()"
