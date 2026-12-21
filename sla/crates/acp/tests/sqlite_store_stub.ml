(* Stub face of lib/sqlite_store.ml: message_seq over a scripted
   table the oracle installs. *)
type t = { seqs : (string * string * int) list ref }
let create () = { seqs = ref [] }
let message_seq store session_id message_id =
  List.find_map
    (fun (s, m, n) -> if s = session_id && m = message_id then Some n else None)
    !(store.seqs)
