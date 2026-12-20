(* Push_sender stub: the event variants server_events
   constructs (lib/push_sender.ml), plus a log rendering the
   SLA host model reproduces. *)
type event =
  | Step_started of { session_id : string }
  | Execution_succeeded of {
      session_id : string;
      idle_message_id : string option;
    }
  | Execution_failed of {
      session_id : string;
      idle_message_id : string option;
      error : Json.t option;
    }
  | Execution_interrupted of { session_id : string }
  | Form_created of {
      form_id : string;
      session_id : string;
      title : string;
      fields : Json.t list;
      metadata : Json.t option;
    }
  | Form_replied of { form_id : string }
  | Form_cancelled of { form_id : string }
  | Permission_asked of {
      request_id : string;
      session_id : string;
      action : string;
      resources : Json.t list;
      save : string list;
      message : string option;
      source : Json.t option;
    }
  | Permission_replied of { request_id : string; session_id : string }
  | Inbox_user_enqueued of { session_id : string }
  | Session_viewed of { session_id : string; created : int }
  | Session_deleted of { session_id : string }
  | Session_archived of { session_id : string }
  | Session_idle of { session_id : string; time : int }

let json_list items =
  Json.to_string (Json.Array items)

let to_log = function
  | Step_started { session_id } ->
      Printf.sprintf "push Step_started session=%s" session_id
  | Execution_succeeded { session_id; idle_message_id } ->
      Printf.sprintf "push Execution_succeeded session=%s idle=%s"
        session_id (Host_log.opt_str idle_message_id)
  | Execution_failed { session_id; idle_message_id; error } ->
      Printf.sprintf "push Execution_failed session=%s idle=%s error=%s"
        session_id (Host_log.opt_str idle_message_id)
        (Host_log.opt_json error)
  | Execution_interrupted { session_id } ->
      Printf.sprintf "push Execution_interrupted session=%s" session_id
  | Form_created { form_id; session_id; title; fields; metadata } ->
      Printf.sprintf
        "push Form_created form=%s session=%s title=%s fields=%s metadata=%s"
        form_id session_id title (json_list fields)
        (Host_log.opt_json metadata)
  | Form_replied { form_id } ->
      Printf.sprintf "push Form_replied form=%s" form_id
  | Form_cancelled { form_id } ->
      Printf.sprintf "push Form_cancelled form=%s" form_id
  | Permission_asked
      { request_id; session_id; action; resources; save; message; source } ->
      Printf.sprintf
        "push Permission_asked request=%s session=%s action=%s resources=%s save=%s message=%s source=%s"
        request_id session_id action (json_list resources)
        (String.concat "," save) (Host_log.opt_str message)
        (Host_log.opt_json source)
  | Permission_replied { request_id; session_id } ->
      Printf.sprintf "push Permission_replied request=%s session=%s"
        request_id session_id
  | Inbox_user_enqueued { session_id } ->
      Printf.sprintf "push Inbox_user_enqueued session=%s" session_id
  | Session_viewed { session_id; created } ->
      Printf.sprintf "push Session_viewed session=%s created=%d" session_id
        created
  | Session_deleted { session_id } ->
      Printf.sprintf "push Session_deleted session=%s" session_id
  | Session_archived { session_id } ->
      Printf.sprintf "push Session_archived session=%s" session_id
  | Session_idle { session_id; time } ->
      Printf.sprintf "push Session_idle session=%s time=%d" session_id time
