(* Shared multi-step runner wiring for the run, TUI and ACP
   surfaces, aligned with opencode: all three drive the same
   session execution loop (core session/runner), differing only
   in how permission asks settle and how the outcome is
   reported.

   - run (noninteractive): --auto approves asks once, otherwise
     asks auto-reject with feedback so the model continues;
     outcome maps to the process exit code.
   - TUI: autoaccept approves non-required asks once, required
     asks still prompt through the interactive callback.
   - ACP: asks go to the client callback; outcome maps to the
     ACP stopReason vocabulary.

   Tool continuation, retry scheduling and initial title
   generation live in Session_runner; this layer adds the
   compaction trigger check before a drain (auto plan from
   Compaction.plan; the summary itself is produced by the
   injected summarizer, mirroring the compaction agent call)
   and unified event/statistics reporting for the surfaces. *)

type surface = Run | Tui | Acp

let surface_to_string = function
  | Run -> "run"
  | Tui -> "tui"
  | Acp -> "acp"

type permission_mode =
  | Noninteractive of { auto : bool }
  | Autoaccept of { ask : Permission.request -> Permission.reply * string option }
  | Interactive of (Permission.request -> Permission.reply * string option)

type event =
  | Runner of Session_runner.event
  | Permission_asked of Permission.request
  | Compaction_started of { session_id : string; reason : string }
  | Compaction_completed of { session_id : string; summary : string }
  | Compaction_skipped of { session_id : string }

type stats = {
  mutable steps : int;
  mutable retries : int;
  mutable titles : int;
  mutable compactions : int;
  mutable permission_asks : int;
}

type compaction_config = {
  settings : Compaction.settings;
  limit : Compaction.limit;
  (* Produces the summary text for a compaction prompt; None
     settles as a failed compaction and the drain proceeds. *)
  summarize : prompt:string -> string option;
}

type t = {
  runner : Session_runner.t;
  store : Session_store.t;
  surface : surface;
  on_event : event -> unit;
  compaction : compaction_config option;
  stats : stats;
  mutable last_compaction : (string * string) option;
}

let ask_of_mode on_event = function
  | Noninteractive { auto } ->
      fun request ->
        on_event (Permission_asked request);
        Permission.noninteractive_reply ~auto request
  | Autoaccept { ask } ->
      fun request -> (
        match Permission.auto_reply ~mode:Permission.Autoaccept request with
        | Some reply -> (reply, None)
        | None ->
            on_event (Permission_asked request);
            ask request)
  | Interactive ask ->
      fun request ->
        on_event (Permission_asked request);
        ask request

let create ~surface ~store ~agents ~cwd ~provider ?title_provider
    ?sleep_ms ?(on_event = fun _ -> ()) ?compaction ?formatter ?tool_output
    ?tool_hooks ~permission_mode () =
  let stats =
    { steps = 0; retries = 0; titles = 0; compactions = 0; permission_asks = 0 }
  in
  let emit event =
    (match event with
    | Runner (Session_runner.Step_started _) -> stats.steps <- stats.steps + 1
    | Runner (Session_runner.Retry_scheduled _) ->
        stats.retries <- stats.retries + 1
    | Runner (Session_runner.Title_generated _) ->
        stats.titles <- stats.titles + 1
    | Permission_asked _ -> stats.permission_asks <- stats.permission_asks + 1
    | Compaction_completed _ -> stats.compactions <- stats.compactions + 1
    | _ -> ());
    on_event event
  in
  let runner =
    Session_runner.create ~store ~agents ~cwd ~provider ?title_provider
      ?sleep_ms
      ~on_event:(fun event -> emit (Runner event))
      ~ask:(ask_of_mode emit permission_mode)
      ?formatter ?tool_output ?tool_hooks ()
  in
  { runner; store; surface; on_event = emit; compaction; stats; last_compaction = None }

let stats t = t.stats
let last_compaction t = t.last_compaction
let interrupt t session_id = Session_runner.interrupt t.runner session_id
let is_active t session_id = Session_runner.is_active t.runner session_id
let pending t session_id = Session_runner.pending t.runner session_id

(* ---------- compaction trigger ---------- *)

let entries_of session =
  List.map (fun message -> Compaction.Message message) (Session.history session)

(* Automatic compaction check before a drain: plan against the
   model ceiling; when due and there is something to summarize,
   run the injected summarizer. A skipped plan is reported so
   surfaces can stay quiet exactly like the original. *)
let maybe_compact t ~session_id ~reason =
  match (t.compaction, Session_store.get t.store session_id) with
  | None, _ -> `Skipped
  | _, None -> `Skipped
  | Some config, Some session ->
      let entries = entries_of session in
      let model =
        Option.value session.Session.model
          ~default:{ Message.id = ""; providerID = ""; variant = None }
      in
      let estimate =
        Compaction.estimate_prompt ~model entries
      in
      (match
         Compaction.plan ~settings:config.settings ~limit:config.limit
           ~model ~reason ~estimate entries
       with
      | Compaction.Skipped ->
          t.on_event (Compaction_skipped { session_id });
          `Skipped
      | Compaction.Proceed { split = None; _ } ->
          t.on_event (Compaction_skipped { session_id });
          `Skipped
      | Compaction.Proceed { prompt; _ } ->
          t.on_event
            (Compaction_started
               {
                 session_id;
                 reason =
                   (match reason with
                   | Compaction.Auto_trigger -> "auto"
                   | Compaction.Overflow_trigger -> "overflow"
                   | Compaction.Manual_trigger -> "manual");
               });
          (match config.summarize ~prompt with
          | Some summary ->
              t.last_compaction <- Some (session_id, summary);
              t.on_event (Compaction_completed { session_id; summary });
              `Compacted summary
          | None -> `Failed))

let compact_now t ~session_id =
  maybe_compact t ~session_id ~reason:Compaction.Manual_trigger

(* ---------- shared prompt path ---------- *)

(* Admit, run the compaction trigger, then drain: the loop
   itself (steps, tool continuation, retry, title) is
   Session_runner's. *)
let prompt t ~session_id ?id ?delivery text =
  match Session_runner.admit t.runner ~session_id ?id ?delivery text with
  | Error _ as error -> error
  | Ok _ ->
      ignore (maybe_compact t ~session_id ~reason:Compaction.Auto_trigger);
      Session_runner.drain t.runner ~session_id ()

let drain t ~session_id ?reach_queue () =
  ignore (maybe_compact t ~session_id ~reason:Compaction.Auto_trigger);
  Session_runner.drain t.runner ~session_id ?reach_queue ()

(* ---------- surface outcome mapping ---------- *)

let exit_code_of_outcome = function
  | Session_runner.Succeeded | Session_runner.No_work -> 0
  | Session_runner.Failed _ | Session_runner.Interrupted
  | Session_runner.Declined | Session_runner.Busy ->
      1

(* run surface: prompt and report the process exit code. *)
let run_prompt t ~session_id ?id text =
  match prompt t ~session_id ?id text with
  | Error message -> (1, Error message)
  | Ok outcome -> (exit_code_of_outcome outcome, Ok outcome)

(* TUI surface: submit steers into the active run; the outcome
   drives the footer/idle rendering. *)
let tui_submit t ~session_id text =
  prompt t ~session_id ~delivery:Session_runner.Steer text

let tui_queue t ~session_id text =
  Session_runner.admit t.runner ~session_id
    ~delivery:Session_runner.Queue text

(* ACP surface: outcome maps to stopReason; finish/error detail
   refines length/refusal/cancelled exactly as Acp.stop_reason. *)
let acp_stop_reason outcome ?finish ?error () =
  let terminal =
    match outcome with
    | Session_runner.Succeeded | Session_runner.No_work -> Acp.Succeeded
    | Session_runner.Interrupted | Session_runner.Declined -> Acp.Interrupted
    | Session_runner.Failed _ | Session_runner.Busy -> Acp.Failed
  in
  Acp.stop_reason ~terminal ?finish ?error ()

let acp_prompt t ~session_id text =
  match prompt t ~session_id text with
  | Error message -> Error message
  | Ok outcome -> Ok (outcome, acp_stop_reason outcome ())
