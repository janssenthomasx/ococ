type reply = Once | Always | Reject
type source = { message_id : string; id : string }
type request = { id : string; session_id : string; action : string; resources : string list;
  save : string list option; source : source option; message : string option; required : bool;
  metadata : (string*string) list }
let permission_rejected_feedback =
  "This non-interactive run cannot ask the user for permission, so the request was rejected. Continue without this action."
