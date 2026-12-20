(* Mirror stub for lib/session_environment.ml: the
   global environment and clear. *)

type t = unit

let global : t = ()
let clear (_ : t) id = Log.add ("envclear:" ^ id)
