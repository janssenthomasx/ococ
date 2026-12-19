type reply = Once | Always | Reject

type request = { id : string; session_id : string; action : string; required : bool }

type mode = Prompt | Autoaccept

let auto_reply ~mode (request : request) =
  match mode with
  | Autoaccept when not request.required -> Some Once
  | _ -> None

let permission_rejected_feedback =
  "This non-interactive run cannot ask the user for permission, so the \
   request was rejected. Continue without this action."

let noninteractive_reply ~auto (request : request) =
  if auto && not request.required then (Once, None)
  else (Reject, Some permission_rejected_feedback)
