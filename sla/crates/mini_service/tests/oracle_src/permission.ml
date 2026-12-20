(* Stub: the Permission surface mini_service reads (reply
   variants + request id/session_id/save), verbatim shapes from
   lib/permission.ml. *)
type reply = Once | Always | Reject

type request = {
  id : string;
  session_id : string;
  save : string list option;
}
