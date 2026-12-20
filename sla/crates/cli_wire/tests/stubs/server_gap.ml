type state = {
  mutable hook :
    (Push_sender.notification -> (Push_sender.notification option, string) result)
    option;
}

let default_state = { hook = None }

let configure ?password:_ ?machines_enabled:_ ?pair_denied:_ ~directory
    ~project_id ?db ?machine_relays:_ ?pty_handoff:_ () =
  let db_s =
    match db with
    | None -> "none"
    | Some db -> string_of_int (Sqlite_store.token db)
  in
  Trace.add
    ("server_gap.configure|" ^ directory ^ "|" ^ project_id ^ "|db=" ^ db_s)

let set_push_hook state hook = state.hook <- Some hook
let clear_push_hook state = state.hook <- None
let has_hook state = state.hook <> None

(* kind: 0 send (possibly edited), 1 skip, 2 error *)
let invoke_push state notification =
  match state.hook with
  | None ->
      Trace.add "push|inline";
      (0, notification, "")
  | Some hook -> (
      match hook notification with
      | Ok None ->
          Trace.add "push|skip";
          (1, notification, "")
      | Ok (Some edited) ->
          Trace.add "push|edited";
          (0, edited, "")
      | Error message ->
          Trace.add ("push|error|" ^ message);
          (2, notification, message))
