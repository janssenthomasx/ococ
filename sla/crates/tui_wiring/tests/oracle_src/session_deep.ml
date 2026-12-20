type state = { id:int }
let make_state () =
  let id = Twlog.next_id "deep_state" in
  Twlog.logf "session_deep.make_state -> %d" id; { id }
type location = { directory:string; workspace_id:string option;
                  project_id:string; subpath:string option }
type fork_error = Fork_message_not_found of string | Fork_empty
let fork_result : (Session.t, [ `Session_not_found | `Fork of fork_error ]) result ref =
  ref (Error `Session_not_found)
let fork state store ~session_id ~before ~default_location =
  Twlog.logf
    "session_deep.fork state=%d store_sessions=[%s] session=%s before=%s dir=%s ws=%s proj=%s sub=%s"
    state.id
    (Twlog.list_s (List.map (fun s -> s.Session.id) store.Session_store.sessions))
    (Twlog.esc session_id) (Twlog.opt_s before)
    (Twlog.esc default_location.directory)
    (Twlog.opt_s default_location.workspace_id)
    (Twlog.esc default_location.project_id)
    (Twlog.opt_s default_location.subpath);
  !fork_result
type revert_error = Revert_busy | Revert_message_not_found of string
let revert_result : (unit, revert_error) result ref = ref (Ok ())
let stage_revert state store ~session_id ~message_id () =
  Twlog.logf "session_deep.stage_revert state=%d session=%s message=%s"
    state.id (Twlog.esc session_id) (Twlog.esc message_id);
  ignore store; !revert_result
let attach_snapshot state snapshot =
  Twlog.logf "session_deep.attach_snapshot state=%d dir=%s" state.id
    (Twlog.esc snapshot.Snapshot.directory)
