(* Sys face: the real Sys surface with readdir driven by the
   Mig_fs fact table. Compiled after mig_fs.ml so Mig_fs's
   Sys_error is the stdlib exception, identical to the one
   re-exported here. *)

include Stdlib.Sys

let readdir path = Array.of_list (Mig_fs.readdir path)
