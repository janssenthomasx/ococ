(* Runner_multistep stub: event type. *)
type event =
  | Runner of Session_runner.event
  | Permission_asked of Permission.request
  | Compaction_started of { session_id : string; reason : string }
  | Compaction_completed of { session_id : string; summary : string }
  | Compaction_skipped of { session_id : string }
