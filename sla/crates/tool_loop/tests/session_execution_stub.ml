(* Mirror stub for Session_execution.is_interrupted: a
   scripted set of interrupted session ids. *)

let interrupted_sessions : string list ref = ref []

let is_interrupted session_id = List.mem session_id !interrupted_sessions
