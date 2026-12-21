(* Sqlite_store stub: scripted message_seq table for
   Run_cmd.fork_session's ?db face. No SQL runs. *)
type t = unit

let seq_table : (string * string * int) list ref = ref []

let reset () = seq_table := []

let set_seq session_id message_id seq =
  seq_table := (session_id, message_id, seq) :: !seq_table

let message_seq _db session_id message_id =
  List.find_map
    (fun (s, m, seq) ->
      if s = session_id && m = message_id then Some seq else None)
    !seq_table
