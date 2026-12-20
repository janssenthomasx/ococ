(* Verbatim permission-footer subset of lib/mini_service.ml. *)

let trim = String.trim

type permission_stage = Permission | Always | Reject_stage

type permission_option = Once | Always_option | Reject_option | Confirm | Cancel

type permission_state = {
  request_id : string;
  session_id : string;
  stage : permission_stage;
  selected : permission_option;
  message : string;
  submitting : bool;
  can_always : bool;
}

let permission_create (request : Permission.request) =
  {
    request_id = request.id;
    session_id = request.session_id;
    stage = Permission;
    selected = Once;
    message = "";
    submitting = false;
    can_always =
      (match request.save with Some (_ :: _) -> true | _ -> false);
  }

let permission_label = function
  | Once -> "Allow once"
  | Always_option -> "Always allow"
  | Reject_option -> "Reject"
  | Confirm -> "Confirm"
  | Cancel -> "Cancel"

(* util/permission.ts permissionAlwaysLines *)
let permission_always_lines ~action ~save =
  match save with
  | [ "*" ] ->
      [ Printf.sprintf "This will always allow %s for this project." action ]
  | _ ->
      "This will always allow the following patterns for this project."
      :: List.map (fun item -> "- " ^ item) save

type permission_reply = {
  session_id : string;
  request_id : string;
  decision : Permission.reply;
  message : string option;
}

let make_reply (state : permission_state) decision message =
  {
    session_id = state.session_id;
    request_id = state.request_id;
    decision;
    message =
      (match message with
       | Some text when trim text <> "" -> Some (trim text)
       | _ -> None);
  }
