(* Mirror stub: Session_deep.repl_forget records into a log. *)

let repl_log : string list ref = ref []

let repl_forget session_id = repl_log := !repl_log @ [ session_id ]
