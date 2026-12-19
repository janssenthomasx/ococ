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

(* [compacted] is goal.ts's in-memory Map<Session.ID, string>: one
   compaction per round when the reviewer's request overflows,
   keyed "goalID:rounds". It is deliberately not persisted; an
   entry lives only until the reviewer answers or a second
   overflow in the same round pauses the goal. Compaction does
   not advance [rounds]; the continuation after a successful
   re-judge does. *)
type t = { ops : ops; compacted : (string, string) Hashtbl.t }

(* The loaded goal plugin instance, for the server session.command
   handler: goal.ts registers /goal through ctx.command.transform
   on the same command registry session.command executes, so the
   handler needs the instance the plugin load created. The cli
   builds exactly one per context (goal_of) and loads it before
   serving; the last created wins. *)
let current : t option ref = ref None

let create ops =
  let t = { ops; compacted = Hashtbl.create 8 } in
  current := Some t;
  t

(* config disable (plugin supervisor remove): the loaded instance
   stops being reachable through execute_server_command /
   notify_deleted, mirroring scope disposal in the original. *)
let clear_current t =
  match !current with Some current_t when current_t == t -> current := None | _ -> ()

let set_current t = current := Some t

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

let round_message ~goal_id (message : Message.t) : Goal.round_message =
  let marker_id =
    match (Message.base_of message).metadata with
    | Some fields -> (
        match List.assoc_opt "goalID" fields with
        | Some (Message.String id) -> Some id
        | _ -> None)
    | None -> None
  in
  match message with
  (* Kickoffs with attachments are stored as user messages; only
     this goal's marker ends the round. Another goal's user
     kickoff still counts as a user message this round. *)
  | Message.Synthetic _ | Message.User _
    when marker_id = Some goal_id ->
      Goal.Round_marker goal_id
  | Message.User m -> Goal.Round_user m.text
  | Message.Assistant m ->
      if
        List.exists
          (function Message.Tool _ -> true | _ -> false)
          m.content
      then Goal.Round_assistant_tool
      else Goal.Round_assistant
  (* A completed compaction hides earlier tool calls from the
     active context and counts as progress. *)
  | Message.Compaction { status = Message.Compaction_completed _; _ } ->
      Goal.Round_compaction_completed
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
        (List.map (round_message ~goal_id) chunk)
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

(* One idle pass; returns true when it admitted a compaction for
   a reviewer overflow. In goal.ts the runner compacts before
   going idle and then runs this hook again on the smaller
   history, so [idle] re-runs the pass after [ops.compact] (the
   cli's compact admission wakes the compaction executor, which
   settles the summary before returning). A second overflow in
   the same round settles paused instead of compacting again:
   the [compacted] key is still set, so the re-run cannot loop
   on the same goal. *)
let idle_pass t ~session_id ~background =
  match
    Goal.idle_gate ~goal:(read t session_id) ~boot:t.ops.boot ~session_id
      ~background
  with
  | Some Goal.Idle_none -> false
  | Some (Goal.Idle_settle (status, reason)) -> (
      match read t session_id with
      | Some goal ->
          settle t session_id goal status reason;
          false
      | None -> false)
  | Some _ -> false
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
      | Goal.Idle_none | Goal.Idle_wait -> false
      | Goal.Idle_settle (status, reason) ->
          (* Non-overflow verdicts already cleared the entry
             above; this clears the second-overflow pause. *)
          Hashtbl.remove t.compacted session_id;
          (match latest with
           | Some latest -> settle t session_id latest status reason
           | None -> ());
          false
      | Goal.Idle_compact ->
          let latest = Option.get latest in
          Hashtbl.replace t.compacted session_id
            (Printf.sprintf "%s:%d" latest.id latest.rounds);
          t.ops.compact ~session_id;
          true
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
                ~delivery:Session_runner.Steer;
              false
          | _ -> false))

let idle t ~session_id ~background =
  try
    while idle_pass t ~session_id ~background do
      ()
    done
  with Failure message ->
    t.ops.log_warning ("goal continuation failed: " ^ message);
    pause_active t session_id Goal.error_pause_reason

(* ---- context reminder hook: returns messages with reminder
   inserted after the first, unless objective already visible ---- *)

let context t ~session_id messages =
  let goal = read t session_id in
  (* Kickoff/continuation synthetics carry the objective too:
     counting only User texts injected a duplicate reminder
     beside every kickoff. *)
  let user_texts =
    List.filter_map
      (function
        | Message.User m -> Some m.text
        | Message.Synthetic m -> Some m.text
        | _ -> None)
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

let is_root_fallback = Session.is_exact_root_fallback

(* Ok true = a kickoff/resume synthetic (or attached prompt) was
   admitted and drives a turn; Ok false = pause/clear wrote state
   only, no turn (goal.ts: those branches return after write). *)
let execute_outcome t ~session_id (input : prompt_input) =
  let goal = read t session_id in
  match
    Goal.command ~goal ~text:input.text ~id:(t.ops.new_id ())
      ~boot:t.ops.boot ~now:(t.ops.now_ms ())
  with
  | Goal.Command_error message -> Error message
  | Goal.Write next ->
      write t session_id next;
      Ok false
  | Goal.Resume resumed ->
      write t session_id (Some resumed);
      (* goal.ts resume synthetic carries no delivery: steer,
         even when the command arrived queued *)
      t.ops.synthetic ~session_id ~text:(Goal.resume_text resumed)
        ~description:None ~metadata:(metadata resumed.id)
        ~delivery:Session_runner.Steer;
      Ok true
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
      Ok true

let execute t ~session_id input =
  Result.map (fun _ -> ()) (execute_outcome t ~session_id input)

(* Command registration shape for the server command list the TUI
   completes from (ctx.command.transform editor.add). *)
let command_registration : Tui_slash.server_command =
  {
    Tui_slash.server_name = Goal.command_name;
    server_description = Some Goal.command_description;
  }

(* session.command invocation for /goal (session/command.ts:
   prompt {text, files?, agents?, skills?}, delivery default
   "steer"). Returns None when the name is not "goal" or the
   goal plugin instance is not loaded, so the caller falls
   through to its command registry / CommandNotFound; a goal
   command failure is the verbatim Error message goal.ts throws
   (usage/describe, "No active goal to pause.", ...), which the
   handler wraps as CommandExecutionError. *)
let prompt_input_of_payload ~text payload : prompt_input =
  let items name =
    match Json.find name payload with
    | Some (Json.Array items) -> items
    | _ -> []
  in
  {
    text;
    files = items "files";
    agents = items "agents";
    skills = items "skills";
    delivery =
      (match Json.find "delivery" payload with
       | Some (Json.String "queue") -> Session_runner.Queue
       | _ -> Session_runner.Steer);
  }

(* Session deletion drops the goal + watchdog timer now, not at
   the next startup sweep. *)
let notify_deleted session_id =
  match !current with
  | Some t -> on_event t ~session_id `Deleted
  | None -> ()

let execute_server_command ~session_id ~name ~text ~payload =
  match !current with
  | Some t when name = Goal.command_name ->
      Some (execute_outcome t ~session_id (prompt_input_of_payload ~text payload))
  | _ -> None
