(* Session runner aligned with opencode core session execution:
   packages/core/src/session/runner/{index,llm,retry}.ts,
   session/inbox.ts (prompt admission and promotion),
   session/run-coordinator.ts + execution.ts (active ownership,
   interrupt), session/title.ts (initial title generation trigger)
   and model-retry.ts (retry schedule).

   Synchronous in-memory runner: the provider is injected, so the
   real transport and mock providers share this loop. Durable
   inbox rows, fibers, location moves/reloads, compaction and
   plugin hooks join with their segments; the observable order
   here is admission -> promotion -> steps (provider turn, tool
   settlement, continuation) -> idle marker. *)

type delivery = Steer | Queue

let delivery_to_string = function Steer -> "steer" | Queue -> "queue"

let delivery_of_string = function
  | "steer" -> Some Steer
  | "queue" -> Some Queue
  | _ -> None

type inbox_item = {
  id : string;
  session_id : string;
  text : string;
  mutable delivery : delivery;
  seq : int;
  time_created : int64;
}

type provider_error = {
  error : Message.error;
  retryable : bool;
  code : string option;
  body : string option;
  http : Provider_error.http_context option;
  raw_message : string option;
  delivery : string option;
}

let provider_error ?code ?raw_message ?(retryable = false) ?body ?http
    ?delivery error =
  { error; retryable; code; body; http; raw_message; delivery }

type request = {
  session_id : string;
  agent : Agent.info;
  model : Message.model_ref;
  step : int;
  attempt : int;
  last_step : bool;
  system : string list;
  history : Message.t list;
}

type provider = request -> (Turn.event list, provider_error) result

type event =
  | Prompt_admitted of inbox_item
  | Prompt_promoted of inbox_item
  | Step_started of { session_id : string; step : int; attempt : int }
  | Retry_scheduled of {
      session_id : string;
      attempt : int;
      delay_ms : int;
      error : Message.error;
    }
  | Assistant_message of { session_id : string; message : Message.t }
  | Title_generated of { session_id : string; title : string }
  | Idle of {
      session_id : string;
      outcome : string;
      error : Message.error option;
    }

type outcome =
  | Succeeded
  | Failed of Message.error
  | Interrupted
  | Declined
  | Busy
  | No_work

let outcome_to_string = function
  | Succeeded -> "succeeded"
  | Failed _ -> "failed"
  | Interrupted -> "interrupted"
  | Declined -> "interrupted"
  | Busy -> "busy"
  | No_work -> "no-work"

(* Host services for the direct built-ins (question form,
   subagent child sessions, websearch provider, skill resolution,
   wait/cancel background work, request_secret store), built per
   session+agent by the CLI wiring. *)
type tool_hooks = {
  question_ask :
    (Tool_task.Question.form_request -> Tool_task.Question.form_state)
    option;
  subagent_handler :
    (Message.json * ((string * Message.json) list -> unit) ->
    (string * Message.json option * (string * Message.json) list option,
     Tool_loop.host_failure)
    result)
    option;
  websearch_handler :
    (Message.json * ((string * Message.json) list -> unit) ->
    (string * Message.json option * (string * Message.json) list option,
     Tool_loop.host_failure)
    result)
    option;
  todo_enabled : bool option;
  full_codemode : bool;
  skill_resolve :
    (string -> (Instructions.skill option, string) result) option;
  instruction_discover : (Tool_read.discover_info -> unit) option;
  wait_handler : (unit -> (string, string) result) option;
  cancel_handler : (string list -> (string, string) result) option;
  env_secret_handler :
    (Tool_hooks.Env_secret.input ->
    (Tool_hooks.Env_secret.result, string) result)
    option;
  shell_env : (unit -> (string * string) list) option;
  redactor : (unit -> Tool_hooks.Env_secret.redactor) option;
  namespace_handler :
    (string ->
    Message.json ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
  media_handler :
    (string ->
    Message.json ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
  cd_handler :
    (Tool_cd_classify.Cd.authorize ->
    string option ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
  classify_handler :
    (Message.json ->
    (string * Message.json option * (string * Message.json) list option,
     string)
    result)
    option;
}

let no_tool_hooks =
  {
    question_ask = None;
    subagent_handler = None;
    websearch_handler = None;
    skill_resolve = None;
    instruction_discover = None;
    wait_handler = None;
    cancel_handler = None;
    env_secret_handler = None;
    shell_env = None;
    redactor = None;
    namespace_handler = None;
    media_handler = None;
    cd_handler = None;
    classify_handler = None;
    todo_enabled = None;
    full_codemode = false;
  }

type t = {
  store : Session_store.t;
  agents : Agent.registry;
  cwd : string;
  provider : provider;
  title_provider : (string -> string option) option;
  sleep_ms : int -> unit;
  on_event : event -> unit;
  ask : Permission.request -> Permission.reply * string option;
  formatter : Formatter.t option;
  tool_output : Tool_output.t option;
  shell_select : Shell_select.t option;
  tool_hooks : (session_id:string -> agent:Agent.info -> tool_hooks) option;
  inbox : inbox_item list ref;
  active : (string, bool ref) Hashtbl.t;
  mutable next_seq : int;
}

let create ~store ~agents ~cwd ~provider ?title_provider
    ?(sleep_ms = fun ms -> Unix.sleepf (float_of_int ms /. 1000.))
    ?(on_event = fun _ -> ())
    ?(ask =
      fun _ -> (Permission.Reject, Some Permission.permission_rejected_feedback))
    ?formatter ?tool_output ?shell_select ?tool_hooks () =
  {
    store;
    agents;
    cwd;
    provider;
    title_provider;
    sleep_ms;
    on_event;
    ask;
    formatter;
    tool_output;
    shell_select;
    tool_hooks;
    inbox = ref [];
    active = Hashtbl.create 8;
    next_seq = 1;
  }

(* ---------- prompt admission (session/inbox.ts) ---------- *)

let session_not_found session_id =
  "Session not found: " ^ session_id

let find_inbox runner id =
  List.find_opt (fun item -> item.id = id) !(runner.inbox)

let find_history_owner runner id =
  Session_store.find_message_owner runner.store id

(* Admission is idempotent by message id: the first admission
   wins, and the same id under another session conflicts with the
   original wording. Default delivery is steer. *)
let admit runner ~session_id ?id ?(delivery = Steer) text =
  match Session_store.get runner.store session_id with
  | None -> Error (session_not_found session_id)
  | Some _ -> (
      let existing =
        match id with
        | None -> None
        | Some id -> (
            match find_inbox runner id with
            | Some item -> Some (item.session_id, item)
            | None -> (
                match find_history_owner runner id with
                | Some (owner, Message.User m) ->
                    Some
                      ( owner,
                        {
                          id;
                          session_id = owner;
                          text = m.text;
                          delivery;
                          seq = 0;
                          time_created = m.base.time_created;
                        } )
                | _ -> None))
      in
      match existing with
      | Some (owner, _) when owner <> session_id ->
          let id = Option.get id in
          Error
            ("Prompt message ID conflicts with an existing durable record: "
            ^ id)
      | Some (_, item) -> Ok item
      | None ->
          let item =
            {
              id =
                (match id with
                | Some id -> id
                | None -> Message.create_id ());
              session_id;
              text;
              delivery;
              seq = runner.next_seq;
              time_created = Message.now_ms ();
            }
          in
          runner.next_seq <- runner.next_seq + 1;
          runner.inbox := !(runner.inbox) @ [ item ];
          runner.on_event (Prompt_admitted item);
          Ok item)

let pending runner session_id =
  List.filter (fun (item : inbox_item) -> item.session_id = session_id) !(runner.inbox)

let set_delivery runner ~session_id ~id delivery =
  match find_inbox runner id with
  | Some item when item.session_id = session_id ->
      item.delivery <- delivery;
      true
  | _ -> false

let steer runner ~session_id ~id = set_delivery runner ~session_id ~id Steer
let queue runner ~session_id ~id = set_delivery runner ~session_id ~id Queue

(* Promotion plan for one boundary (inbox.ts plan): steered
   prompts go first, in admission order; with no steers, one
   queued prompt at the head goes when the boundary may reach
   queued input. *)
let promotable runner session_id ~reach_queue =
  let items = pending runner session_id in
  let steers = List.filter (fun (item : inbox_item) -> item.delivery = Steer) items in
  if steers <> [] then steers
  else if reach_queue then
    match List.find_opt (fun (item : inbox_item) -> item.delivery = Queue) items with
    | Some item -> [ item ]
    | None -> []
  else []

(* Boundary planning (session/inbox.ts plan + runner/index.ts
   reach): pure decisions over pending inbox rows. Prompts are
   user/synthetic; controls are compaction/move. A move changes
   the context's Location: never pull compaction across it.
   Within that boundary, compact before promoting even earlier
   steers so their text stays verbatim after the checkpoint. *)

type inbox_kind = User | Synthetic | Compaction | Move

type plan_item = { plan_id : string; kind : inbox_kind; delivery : delivery }

type reach = Steer_reach | Control_reach | Input_reach

let reach_to_string = function
  | Steer_reach -> "steer"
  | Control_reach -> "control"
  | Input_reach -> "input"

type boundary =
  | Empty
  | Parked
  | Promote of plan_item list
  | Control of plan_item

let is_prompt item = item.kind = User || item.kind = Synthetic
let is_control item = not (is_prompt item)

let plan pending reach =
  let steers = List.filter (fun item -> item.delivery = Steer) pending in
  let rec take_prompts = function
    | item :: rest when is_prompt item -> item :: take_prompts rest
    | _ -> []
  in
  let prompts = take_prompts steers in
  let control = List.find_opt is_control steers in
  match control with
  | Some control when prompts = [] || control.kind = Compaction ->
      Control control
  | _ -> (
      if prompts <> [] then Promote prompts
      else
        match List.find_opt (fun item -> item.delivery = Queue) pending with
        | None -> Empty
        | Some queued ->
            if is_prompt queued then
              if reach = Input_reach then Promote [ queued ] else Parked
            else if reach = Steer_reach then Parked
            else Control queued)

type position = Fresh of bool (* forced *) | Between_turns | Continue of int

type promotable = Promotable_input | Promotable_steer

let reach_of position entering promotable =
  match position with
  | Continue _ -> if entering then Control_reach else Steer_reach
  | Fresh _ | Between_turns ->
      if promotable = Promotable_steer then Control_reach else Input_reach

(* ---------- active ownership / interrupt ---------- *)

let is_active runner session_id = Hashtbl.mem runner.active session_id

(* Idle interruption is a no-op returning false; interrupting an
   active run is accepted once and settles at the next boundary. *)
let interrupt runner session_id =
  match Hashtbl.find_opt runner.active session_id with
  | None -> false
  | Some flag ->
      if !flag then false
      else begin
        flag := true;
        true
      end

let interrupted runner session_id =
  match Hashtbl.find_opt runner.active session_id with
  | Some flag -> !flag
  | None -> false

(* ---------- retry policy (model-retry.ts) ---------- *)

let retry_after_max_ms = 15 * 60 * 1000
let max_retries = 10
let max_timeout_retries = 3
let unreachable_window_ms = 60 * 60 * 1000
let unreachable_gap_max_ms = 30_000

let unreachable_codes =
  [ "ENOTFOUND"; "EAI_AGAIN"; "ENETUNREACH"; "EHOSTUNREACH"; "ENETDOWN" ]

(* The main path spells a network failure "provider.transport"
   (to-session-error) while one-shot transport mapping keeps
   "network": one class for retry judgement. *)
let is_network_class type_ =
  type_ = "network" || type_ = "provider.transport"

let is_unreachable (error : provider_error) =
  is_network_class error.error.type_
  &&
  match error.code with
  | Some code -> List.mem code unreachable_codes
  | None -> false

let contains_ci haystack needle =
  let haystack = String.lowercase_ascii haystack
  and needle = String.lowercase_ascii needle in
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen
    && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

let is_certificate_failure (error : provider_error) =
  is_network_class error.error.type_
  && List.exists
       (contains_ci
          ((Option.value error.code ~default:"") ^ " " ^ error.error.message))
       [
         "ERR_CERT_";
         "ERR_TLS_CERT_";
         "DEPTH_ZERO_SELF_SIGNED_CERT";
         "SELF_SIGNED_CERT_IN_CHAIN";
         "UNABLE_TO_VERIFY_LEAF_SIGNATURE";
         "UNABLE_TO_GET_ISSUER_CERT";
         "CERT_HAS_EXPIRED";
         "CERT_NOT_YET_VALID";
         "CERT_SIGNATURE_FAILURE";
         "CERT_REVOKED";
         "HOSTNAME_MISMATCH";
         "UNKNOWN_CA";
         "certificate verify failed";
         "certificate chain verification failed";
         "certificate does not match host";
         "self-signed certificate";
         "self signed certificate";
       ]

(* Exponential from 2s capped at 10s per gap; a provider
   retry-after raises the gap, bounded to 15 minutes.
   model-retry.ts schedule is jittered (x[0.8,1.2]) BEFORE the
   retry-after max, so retry-after stays a hard floor; the
   result is ceiled. [jitter] is injectable for tests. *)
let default_jitter () = 0.8 +. Random.float 0.4

let retry_delay_ms ?(jitter = default_jitter) ~retry_index
    (error : provider_error) =
  let base = if retry_index >= 3 then 10_000 else 2000 lsl retry_index in
  let jittered =
    int_of_float (Float.ceil (float_of_int base *. jitter ()))
  in
  (* model-retry.ts retryAfter: only RateLimit / Provider reasons
     raise the gap; a quota refusal keeps the plain backoff. *)
  match (error.error.type_, error.error.retryAfterMs) with
  | ( ("rate-limit" | "provider.rate-limit" | "internal"
      | "provider.internal"),
      Some retry_after ) ->
      max jittered (min retry_after retry_after_max_ms)
  | _ -> jittered

type retry_state = {
  mutable general : int;
  mutable timeouts : int;
  mutable unreachable_waited_ms : int;
  (* Wall-clock start of the unreachable window (first proposed
     unreachable failure) and its gap count; the window is
     Schedule.during(1h) from that instant, attempt time and
     hook-rewritten delays included. *)
  mutable unreachable_started_ms : int option;
  mutable unreachable_count : int;
  jitter : unit -> float;
  now_ms : unit -> int;
}

let fresh_retry_state ?(jitter = default_jitter)
    ?(now_ms = fun () -> Int64.to_int (Message.now_ms ())) () =
  {
    general = 0;
    timeouts = 0;
    unreachable_waited_ms = 0;
    unreachable_started_ms = None;
    unreachable_count = 0;
    jitter;
    now_ms;
  }

type retry_policy_decision = { delay_ms : int; retry : bool }

(* Unreachable gaps: exponential from 2s capped at 30s per gap
   (model-retry.ts unreachableSchedule), jittered then re-capped
   at 30s (jitter scales the capped gap by up to 1.2). *)
let unreachable_delay_ms ?(jitter = default_jitter) count =
  let base =
    if count >= 4 then unreachable_gap_max_ms else 2000 lsl count
  in
  min unreachable_gap_max_ms
    (int_of_float (Float.ceil (float_of_int base *. jitter ())))

(* model-retry.ts policy: every failure but a certificate failure
   advances a schedule, retryable or not -- the session.retry hook
   still sees the decision and may flip it. None only when the
   schedule is exhausted (10 general retries, or the unreachable
   hour), which is also when the hook is not called. Unreachable
   failures retry on their own one-hour budget without spending
   the general allowance, but only while retry is proposed; an
   unproposed unreachable failure spends the general schedule.
   Timeouts cap at three retries. *)
let retry_policy_decision state (error : provider_error) =
  if is_certificate_failure error then None
  else if error.retryable && is_unreachable error then
    let now = state.now_ms () in
    let started =
      match state.unreachable_started_ms with
      | Some started -> started
      | None ->
          state.unreachable_started_ms <- Some now;
          now
    in
    if now - started >= unreachable_window_ms then None
    else
      let delay =
        unreachable_delay_ms ~jitter:state.jitter
          state.unreachable_count
      in
      state.unreachable_count <- state.unreachable_count + 1;
      state.unreachable_waited_ms <-
        state.unreachable_waited_ms + delay;
      Some
        { delay_ms = delay; retry = state.timeouts <= max_timeout_retries }
  else if state.general >= max_retries then None
  else begin
    state.general <- state.general + 1;
    if error.error.type_ = "timeout" then
      state.timeouts <- state.timeouts + 1;
    Some
      {
        delay_ms =
          retry_delay_ms ~jitter:state.jitter
            ~retry_index:(state.general - 1) error;
        retry = error.retryable && state.timeouts <= max_timeout_retries;
      }
  end

(* The delay before the next attempt, or None when the failure
   must settle without a hook to consult. *)
let retry_decision state (error : provider_error) =
  match retry_policy_decision state error with
  | Some { delay_ms; retry = true } -> Some delay_ms
  | _ -> None

(* runner/retry.ts decide: the session.retry hook may refuse
   (decision.retry false) or override the delay; a finite
   non-negative delay is ceiled, anything else keeps the policy
   delay. [hook] returns the mutated decision delay, or None to
   refuse the retry. *)
let apply_retry_hook ~delay_ms hook =
  match hook with
  | None -> None
  | Some delay ->
      if Float.is_finite delay && delay >= 0. then
        Some (int_of_float (Float.ceil delay))
      else Some delay_ms

(* model-retry.ts notRun / retryOneShot: one-shot generations
   retry only failures the provider never ran. An http status
   >= 400 with an x-should-retry hint decides outright; else
   RateLimit always, Provider only 503/529, Network only
   not-sent delivery or pre-connection codes (ENETUNREACH /
   ENETDOWN excluded: they can fail a response being read). *)
let not_sent_codes = [ "ECONNREFUSED"; "ENOTFOUND"; "EAI_AGAIN" ]

let not_run (error : provider_error) =
  let hint =
    match error.http with
    | Some http when http.Provider_error.status >= 400 ->
        List.assoc_opt "x-should-retry" http.Provider_error.headers
    | _ -> None
  in
  match hint with
  | Some "true" -> true
  | Some "false" -> false
  | _ -> (
      match error.error.type_ with
      | "rate-limit" | "provider.rate-limit" -> true
      | "internal" | "provider.internal" -> (
          match error.error.status with
          | Some (503 | 529) -> true
          | _ -> false)
      | "network" | "provider.transport" ->
          error.delivery = Some "not-sent"
          ||
          (match error.code with
           | Some code -> List.mem code not_sent_codes
           | None -> false)
      | _ -> false)

let one_shot_retries = 3

(* Retry a one-shot call at most [one_shot_retries] times, only
   on not-run failures, sharing the policy schedule (jitter,
   retry-after, certificate refusal). [sleep_ms] is injectable. *)
let retry_one_shot ?(sleep_ms = fun ms ->
      Unix.sleepf (float_of_int ms /. 1000.)) run =
  let state = fresh_retry_state () in
  let rec go retries =
    match run () with
    | Ok _ as ok -> ok
    | Error error -> (
        match
          retry_policy_decision state
            { error with retryable = not_run error }
        with
        | Some { delay_ms; retry = true }
          when retries < one_shot_retries ->
            sleep_ms delay_ms;
            go (retries + 1)
        | _ -> Error error)
  in
  go 0

(* ---------- title generation trigger (session/title.ts) ---------- *)

let truncate_title = Message.truncate_title

(* Initial title: root session, still untitled, after the first
   prompt is promoted. The original runs this beside the turn;
   here it settles before the first step. *)
let maybe_generate_title runner (session : Session.t) first_text =
  match (session.parentID, runner.title_provider) with
  | None, Some generate when Session.is_exact_root_fallback session -> (
      match generate first_text with
      | Some raw ->
          let title = truncate_title (String.trim raw) in
          if title <> "" then begin
            session.title <- Some title;
            Session.touch session;
            runner.on_event
              (Title_generated { session_id = session.id; title })
          end
      | None -> ())
  | _ -> ()

(* ---------- drain ---------- *)

let agent_of runner (session : Session.t) =
  let id = Option.value session.agent ~default:Agent.default_id in
  match Agent.get runner.agents id with
  | Some agent -> Ok agent
  | None -> Error ("Agent not found: " ^ id)

let model_of (session : Session.t) =
  Option.value session.model
    ~default:{ Message.id = ""; providerID = ""; variant = None }

let settled_content (turn : Turn.result)
    (settled : Tool_loop.settled list) =
  List.map
    (function
      | Message.Tool tool as content -> (
          match
            List.find_opt
              (fun (s : Tool_loop.settled) -> s.call.id = tool.id)
              settled
          with
          | Some s -> s.content
          | None -> content)
      | content -> content)
    turn.content

let append_idle runner session outcome error =
  let message = Message.idle ?error outcome in
  ignore (Session.add_message session message);
  (* session-view: execution terminal sets idle+outcome on the
     live session (projector projectIdle/setIdle). *)
  Session_view.apply_execution session
    ~now:(Message.time_created message) ~outcome ~reason:"user";
  runner.on_event
    (Idle { session_id = Session.id session; outcome; error })

(* One provider attempt loop for a step, with retry scheduling.
   Attempt numbering matches the original: the first retry is
   attempt 2. *)
let call_provider runner ~session_id request =
  let state = fresh_retry_state () in
  let rec go attempt =
    if interrupted runner session_id then `Interrupted
    else
      match runner.provider { request with attempt } with
      | Ok events -> `Events events
      | Error error -> (
          match retry_decision state error with
          | None -> `Failed error.error
          | Some delay_ms ->
              runner.on_event
                (Retry_scheduled
                   {
                     session_id;
                     attempt = attempt + 1;
                     delay_ms;
                     error = error.error;
                   });
              runner.sleep_ms delay_ms;
              go (attempt + 1))
  in
  go 1

let drain runner ~session_id ?(reach_queue = true) () =
  match Session_store.get runner.store session_id with
  | None -> Error (session_not_found session_id)
  | Some session ->
      if is_active runner session_id then Ok Busy
      else
        let promoted = promotable runner session_id ~reach_queue in
        if promoted = [] then Ok No_work
        else begin
          let flag = ref false in
          Hashtbl.replace runner.active session_id flag;
          let finish outcome =
            Hashtbl.remove runner.active session_id;
            Ok outcome
          in
          (* Promote admitted prompts into history. *)
          runner.inbox :=
            List.filter
              (fun item -> not (List.memq item promoted))
              !(runner.inbox);
          List.iter
            (fun item ->
              let message =
                Message.User
                  {
                    base =
                      {
                        Message.id = item.id;
                        metadata = None;
                        time_created = item.time_created;
                      };
                    text = item.text;
                    files = None;
                    agents = None;
                    skills = None;
                  }
              in
              ignore (Session.add_message session message);
              runner.on_event (Prompt_promoted item))
            promoted;
          maybe_generate_title runner session (List.hd promoted).text;
          match agent_of runner session with
          | Error message ->
              let error : Message.error =
                {
                  type_ = "agent-not-found";
                  message;
                  status = None;
                  retryAfterMs = None;
                }
              in
              append_idle runner session "failed" (Some error);
              finish (Failed error)
          | Ok agent ->
              let model = model_of session in
              let paths = Global_paths.current () in
              let system =
                Agent.system_parts
                  ~default_prompt:(System_prompt.make Tool_loop.names)
                  agent
                  ~initial_instructions:
                    (System_prompt.builtin_instructions
                       ~directory:runner.cwd
                       ~project_directory:
                         (System_prompt.project_directory runner.cwd)
                       ~git:(System_prompt.is_git_directory runner.cwd)
                       ~tmp:paths.tmp)
              in
              let saved = ref [] in
              let rec step_loop step =
                let last_step =
                  match agent.steps with
                  | Some max -> step >= max
                  | None -> false
                in
                runner.on_event
                  (Step_started { session_id; step; attempt = 1 });
                let request =
                  {
                    session_id;
                    agent;
                    model;
                    step;
                    attempt = 1;
                    last_step;
                    system;
                    history = Session.history session;
                  }
                in
                match call_provider runner ~session_id request with
                | `Interrupted ->
                    append_idle runner session "interrupted" None;
                    finish Interrupted
                | `Failed error ->
                    append_idle runner session "failed" (Some error);
                    finish (Failed error)
                | `Events events -> (
                    match Turn.complete (Turn.fold events) with
                    | Error message ->
                        let error : Message.error =
                          {
                            type_ = "stream";
                            message;
                            status = None;
                            retryAfterMs = None;
                          }
                        in
                        append_idle runner session "failed" (Some error);
                        finish (Failed error)
                    | Ok turn ->
                        let structured =
                          Codemode_agents_wire.expected_output session
                        in
                        let hooks =
                          match runner.tool_hooks with
                          | Some build -> build ~session_id ~agent
                          | None -> no_tool_hooks
                        in
                        let context =
                          Tool_loop.make_context ~cwd:runner.cwd
                            ~permission_scope:(Project_id.resolve runner.cwd)
                            ~session_id
                            ~policy:
                              (Permission.from_rules [ agent.permissions ])
                            ~saved ~ask:runner.ask ~last_step
                            ?formatter:runner.formatter
                            ?tool_output:runner.tool_output
                            ?shell_select:runner.shell_select
                            ?question_ask:hooks.question_ask
                            ?subagent_handler:hooks.subagent_handler
                            ?websearch_handler:hooks.websearch_handler
                            ?skill_resolve:hooks.skill_resolve
                            ?instruction_discover:hooks.instruction_discover
                            ?wait_handler:hooks.wait_handler
                            ?cancel_handler:hooks.cancel_handler
                            ?env_secret_handler:hooks.env_secret_handler
                            ?shell_env:hooks.shell_env
                            ?redactor:hooks.redactor
                            ?namespace_handler:hooks.namespace_handler
                            ?media_handler:hooks.media_handler
                            ?cd_handler:hooks.cd_handler
                            ?classify_handler:hooks.classify_handler
                            ?todo_enabled:hooks.todo_enabled
                            ~full_codemode:hooks.full_codemode
                            ?ends_turn_tool:
                              (Option.map
                                 (fun _ -> "structured_output")
                                 structured)
                            ?structured_output:
                              (Option.map
                                 (fun _ ->
                                   Codemode_agents_wire
                                   .structured_output_handler session)
                                 structured)
                            ()
                        in
                        let result = Tool_loop.settle_turn context turn in
                        let message =
                          Message.assistant ~agent:agent.id ~model
                            ?error:
                              (if result.declined || interrupted runner session_id
                               then
                                 Some
                                   {
                                     Message.type_ = "aborted";
                                     message = "Step interrupted";
                                     status = None;
                                     retryAfterMs = None;
                                   }
                               else None)
                            ?time_first_token:turn.time_first_token
                            ?time_streamed:turn.time_streamed
                            ~time_completed:(Message.now_ms ())
                            ~finish:
                              (Turn.finish_reason_to_string
                                 turn.finish.reason)
                            ~tokens:turn.tokens
                            (settled_content turn result.settled)
                        in
                        ignore (Session.add_message session message);
                        runner.on_event
                          (Assistant_message { session_id; message });
                        if interrupted runner session_id then begin
                          append_idle runner session "interrupted" None;
                          finish Interrupted
                        end
                        else if result.declined then begin
                          append_idle runner session "interrupted" None;
                          finish Declined
                        end
                        else if result.needs_continuation then
                          step_loop (step + 1)
                        else begin
                          append_idle runner session "succeeded" None;
                          finish Succeeded
                        end)
              in
              step_loop 1
        end

(* Admit then drain: the common prompt path. *)
let prompt runner ~session_id ?id ?delivery text =
  match admit runner ~session_id ?id ?delivery text with
  | Error _ as error -> error
  | Ok _ -> drain runner ~session_id ()
