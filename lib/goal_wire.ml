(* Goal plugin wiring aligned with opencode
   packages/core/src/plugin/goal.ts (Plugin effect): storage
   read/write/replace/settle, rpc get + changed event, /goal
   command execute, experimental.idle hook, context reminder hook,
   execution-event watchdog, startup sweep.
   Pure decisions live in Goal; this layer performs the effects
   through injected operations (plugin storage, session
   synthetic/prompt/generate/compact, timers), mirroring the
   original ctx.storage / ctx.session / ctx.rpc / FiberMap. *)

type storage = {
  get : string -> Json.t option;
  set : string -> Json.t -> unit;
  remove : string -> unit;
  scan : string -> (string * Json.t) list;
}

type prompt_input = {
  text : string;
  files : Json.t list;
  agents : Json.t list;
  skills : Json.t list;
  delivery : Session_runner.delivery;
}

type ops = {
  storage : storage;
  emit_changed : session_id:string -> Goal.state option -> unit;
  synthetic :
    session_id:string ->
    text:string ->
    description:string option ->
    metadata:(string * Message.json) list ->
    delivery:Session_runner.delivery ->
    unit;
  prompt :
    session_id:string ->
    input:prompt_input ->
    text:string ->
    metadata:(string * Message.json) list ->
    unit;
  generate : session_id:string -> prompt:string -> (string, string) result;
  compact : session_id:string -> unit;
  get_session : string -> Session.t option;
  update_title : session_id:string -> title:string -> unit;
  history : session_id:string -> Message.t list;
  (* newest first, all stored messages *)
  now_ms : unit -> float;
  new_id : unit -> string;
  boot : string;
  arm_timer : session_id:string -> delay_ms:int -> (unit -> unit) -> unit;
  disarm_timer : session_id:string -> unit;
  has_timer : session_id:string -> bool;
  log_warning : string -> unit;
}

type t = { ops : ops; compacted : (string, string) Hashtbl.t }

let create ops = { ops; compacted = Hashtbl.create 8 }

let read t session_id =
  Option.bind (t.ops.storage.get (Goal.storage_key session_id))
    Goal.state_of_json

(* rpc get: goal or null *)
let rpc_get t session_id = read t session_id

let write t session_id goal =
  (match goal with
   | Some goal ->
       t.ops.storage.set (Goal.storage_key session_id)
         (Goal.state_to_json goal)
   | None -> t.ops.storage.remove (Goal.storage_key session_id));
  t.ops.emit_changed ~session_id goal

let replace t session_id expected next =
  if Goal.replace_applies ~expected ~current:(read t session_id) then begin
    write t session_id (Some next);
    true
  end
  else false

let settle t session_id goal status reason =
  ignore
    (replace t session_id goal
       (Goal.settle goal status reason (t.ops.now_ms ())))

let pause_active t session_id reason =
  match read t session_id with
  | Some ({ Goal.status = Goal.Active; _ } as goal) ->
      settle t session_id goal Goal.Paused reason
  | _ -> ()

let metadata goal_id =
  [ ("source", Message.String "goal"); ("goalID", Message.String goal_id) ]

(* ---- round scan over stored history (newest first, paged 20) ---- *)

let round_message (message : Message.t) : Goal.round_message =
  let goal_id =
    match (Message.base_of message).metadata with
    | Some fields -> (
        match List.assoc_opt "goalID" fields with
        | Some (Message.String id) -> Some id
        | _ -> None)
    | None -> None
  in
  match (message, goal_id) with
  | (Message.Synthetic _ | Message.User _), Some id -> Goal.Round_marker id
  | Message.User m, None -> Goal.Round_user m.text
  | Message.Assistant m, _ ->
      if
        List.exists
          (function Message.Tool _ -> true | _ -> false)
          m.content
      then Goal.Round_assistant_tool
      else Goal.Round_assistant
  | _ -> Goal.Round_other

let round t session_id goal_id =
  let messages = t.ops.history ~session_id in
  let rec page progress texts rest =
    let chunk, rest =
      let rec take n acc = function
        | [] -> (List.rev acc, [])
        | x :: xs when n > 0 -> take (n - 1) (x :: acc) xs
        | xs -> (List.rev acc, xs)
      in
      take 20 [] rest
    in
    match
      Goal.round_page ~goal_id ~progress ~texts
        (List.map round_message chunk)
    with
    | `Found result -> result
    | `More (progress, texts) ->
        if List.length chunk < 20 then (true, None)
        else page progress texts rest
  in
  page false [] messages

(* ---- judge generate: two attempts, overflow distinct ---- *)

let judge t session_id goal shells users =
  let prompt = Goal.judge_prompt goal ~shells ~users in
  let attempt () =
    match t.ops.generate ~session_id ~prompt with
    | Error message when message = "ContextOverflow" -> `Overflow
    | Error message -> raise (Failure message)
    | Ok text ->
        `Verdict
          (Goal.usable_verdict ~shells ~users (Goal.parse_verdict text))
  in
  match attempt () with
  | `Verdict None -> attempt ()
  | result -> result

(* ---- experimental.idle hook ---- *)

let idle t ~session_id ~background =
  try
    match Goal.idle_gate ~goal:(read t session_id) ~boot:t.ops.boot
            ~session_id ~background with
    | Some Goal.Idle_none -> ()
    | Some (Goal.Idle_settle (status, reason)) -> (
        match read t session_id with
        | Some goal -> settle t session_id goal status reason
        | None -> ())
    | Some _ -> ()
    | None -> (
        let goal = Option.get (read t session_id) in
        let shells = Goal.own_shells ~session_id background in
        let progress, users = round t session_id goal.id in
        let verdict = judge t session_id goal shells users in
        if verdict <> `Overflow then Hashtbl.remove t.compacted session_id;
        let latest = read t session_id in
        match
          Goal.idle_decide ~goal ~latest ~progress
            ~compacted_key:(Hashtbl.find_opt t.compacted session_id)
            ~now:(t.ops.now_ms ()) verdict
        with
        | Goal.Idle_none | Goal.Idle_wait -> ()
        | Goal.Idle_settle (status, reason) ->
            Hashtbl.remove t.compacted session_id;
            (match latest with
             | Some latest -> settle t session_id latest status reason
             | None -> ())
        | Goal.Idle_compact ->
            let latest = Option.get latest in
            Hashtbl.replace t.compacted session_id
              (Printf.sprintf "%s:%d" latest.id latest.rounds);
            t.ops.compact ~session_id
        | Goal.Idle_continue next -> (
            match latest with
            | Some latest when replace t session_id latest next ->
                let verdict =
                  match verdict with
                  | `Verdict (Some verdict) -> verdict
                  | _ -> assert false
                in
                t.ops.synthetic ~session_id
                  ~text:
                    (Goal.continuation next
                       (Goal.continuation_feedback verdict))
                  ~description:None ~metadata:(metadata next.id)
                  ~delivery:Session_runner.Steer
            | _ -> ()))
  with Failure message ->
    t.ops.log_warning ("goal continuation failed: " ^ message);
    pause_active t session_id Goal.error_pause_reason

(* ---- context reminder hook: returns messages with reminder
   inserted after the first, unless objective already visible ---- *)

let context t ~session_id messages =
  let goal = read t session_id in
  let user_texts =
    List.filter_map
      (function Message.User m -> Some m.text | _ -> None)
      messages
  in
  match
    Goal.reminder_index ~goal ~user_texts
      ~message_count:(List.length messages)
  with
  | None -> messages
  | Some index ->
      let goal = Option.get goal in
      let reminder = Message.user (Goal.reminder goal.objective) in
      let rec insert i = function
        | [] -> [ reminder ]
        | x :: xs when i = 0 -> reminder :: x :: xs
        | x :: xs -> x :: insert (i - 1) xs
      in
      if index = 0 then reminder :: messages else insert index messages

(* ---- watchdog: execution events ---- *)

let watch t session_id =
  match read t session_id with
  | Some ({ Goal.status = Goal.Active; _ } as goal) ->
      t.ops.arm_timer ~session_id ~delay_ms:Goal.wait_limit_ms (fun () ->
          settle t session_id goal Goal.Paused Goal.wait_pause_reason)
  | _ -> ()

let rec touch t session_id =
  match t.ops.get_session session_id with
  | Some session -> (
      match session.Session.parentID with
      | None -> ()
      | Some parent ->
          if t.ops.has_timer ~session_id:parent then watch t parent
          else touch t parent)
  | None -> ()

type execution_event =
  [ `Deleted
  | `Step_started
  | `Step_ended
  | `Execution_started
  | `Execution_succeeded
  | `Execution_interrupted of string
  | `Execution_failed of string ]

let on_event t ~session_id (event : execution_event) =
  match Goal.event_action event with
  | Goal.Event_none -> ()
  | Goal.Event_watch -> watch t session_id
  | Goal.Event_unwatch -> t.ops.disarm_timer ~session_id
  | Goal.Event_touch -> touch t session_id
  | Goal.Event_pause reason -> pause_active t session_id reason
  | Goal.Event_deleted ->
      t.ops.disarm_timer ~session_id;
      t.ops.storage.remove (Goal.storage_key session_id)

(* ---- startup sweep ---- *)

let sweep t =
  t.ops.storage.scan Goal.storage_prefix
  |> List.iter (fun (key, value) ->
         let session_id =
           String.sub key
             (String.length Goal.storage_prefix)
             (String.length key - String.length Goal.storage_prefix)
         in
         let goal = Goal.state_of_json value in
         match
           Goal.sweep
             ~session_exists:(t.ops.get_session session_id <> None)
             ~goal ~boot:t.ops.boot
         with
         | Goal.Sweep_drop -> t.ops.storage.remove key
         | Goal.Sweep_pause ->
             settle t session_id (Option.get goal) Goal.Paused
               Goal.restart_pause_reason
         | Goal.Sweep_keep -> ())

(* ---- /goal command execute ---- *)

let is_root_fallback (session : Session.t) =
  match session.title with
  | None -> true
  | Some title ->
      let prefix = "New session - " in
      String.length title > String.length prefix
      && String.sub title 0 (String.length prefix) = prefix

let execute t ~session_id (input : prompt_input) =
  let goal = read t session_id in
  match
    Goal.command ~goal ~text:input.text ~id:(t.ops.new_id ())
      ~boot:t.ops.boot ~now:(t.ops.now_ms ())
  with
  | Goal.Command_error message -> Error message
  | Goal.Write next ->
      write t session_id next;
      Ok ()
  | Goal.Resume resumed ->
      write t session_id (Some resumed);
      t.ops.synthetic ~session_id ~text:(Goal.resume_text resumed)
        ~description:None ~metadata:(metadata resumed.id) ~delivery:input.delivery;
      Ok ()
  | Goal.Create created ->
      write t session_id (Some created);
      (match t.ops.get_session session_id with
       | Some session when is_root_fallback session ->
           t.ops.update_title ~session_id
             ~title:(Goal.kickoff_title created.objective)
       | _ -> ());
      let kickoff = Goal.kickoff created.objective in
      let attached =
        input.files <> [] || input.agents <> [] || input.skills <> []
      in
      if attached then
        t.ops.prompt ~session_id ~input ~text:kickoff
          ~metadata:(metadata created.id)
      else
        t.ops.synthetic ~session_id ~text:kickoff
          ~description:(Some (Goal.kickoff_description created.objective))
          ~metadata:(metadata created.id) ~delivery:input.delivery;
      Ok ()

(* Command registration shape for the server command list the TUI
   completes from (ctx.command.transform editor.add). *)
let command_registration : Tui_slash.server_command =
  {
    Tui_slash.server_name = Goal.command_name;
    server_description = Some Goal.command_description;
  }
