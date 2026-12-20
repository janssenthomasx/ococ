(* Oracle for the session_runner SLA port.

   lib/session_runner.ml's dependency closure (Message, Agent,
   Session, Session_store, Session_view, Turn, Tool_loop,
   Permission, System_prompt, Codemode_agents_wire, ...) is
   host-side and too heavy to link standalone, so this oracle
   replicates the tested pure entry points from
   lib/session_runner.ml (admission/promotion/plan/reach,
   active/interrupt, retry policy, not_run, one-shot decision,
   title decision, agent/model/settled decisions, drain and
   step decisions) plus Message.truncate_title
   (lib/message.ml) and Agent.default_id (lib/agent.ml),
   transcribed from the originals. State is explicit here
   exactly as in the SLA port (inbox list, active assoc list,
   next_seq; retry counters), mirroring the original's
   ref/Hashtbl/mutable-record observable behavior. Jitter and
   clock readings are injected per decision, as in the port.
   Canonical lines must match session_runner_harness.sla. *)

(* ---- replicated types ---- *)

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
  time_created : int;
}

type message_error = {
  type_ : string;
  message : string;
  status : int option;
  retry_after_ms : int option;
}

type http_context = {
  url : string;
  status : int;
  headers : (string * string) list;
}

type provider_error = {
  error : message_error;
  retryable : bool;
  code : string option;
  body : string option;
  http : http_context option;
  raw_message : string option;
  delivery : string option;
}

let provider_error ?code ?raw_message ?(retryable = false) ?body ?http
    ?delivery error =
  { error; retryable; code; body; http; raw_message; delivery }

type outcome =
  | Succeeded
  | Failed of message_error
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

type runner_state = {
  inbox : inbox_item list;
  active : (string * bool) list;
  next_seq : int;
}

let fresh_state = { inbox = []; active = []; next_seq = 1 }
let session_not_found session_id = "Session not found: " ^ session_id

let find_inbox state id =
  List.find_opt (fun (item : inbox_item) -> item.id = id) state.inbox

type history_owner = { owner : string; text : string; time_created : int }

(* admit: session_exists / history_owner / generated_id /
   now_ms are the host inputs (Session_store.get,
   find_message_owner projected to a user message,
   Message.create_id, Message.now_ms). *)
let admit_decide state ~session_exists ~session_id ?id ?(delivery = Steer)
    ~history_owner ~generated_id ~now_ms text =
  if not session_exists then (state, Error (session_not_found session_id), false)
  else
    let existing =
      match id with
      | None -> None
      | Some id -> (
          match find_inbox state id with
          | Some item -> Some (item.session_id, item)
          | None -> (
              match history_owner with
              | Some h ->
                  Some
                    ( h.owner,
                      {
                        id;
                        session_id = h.owner;
                        text = h.text;
                        delivery;
                        seq = 0;
                        time_created = h.time_created;
                      } )
              | None -> None))
    in
    match existing with
    | Some (owner, _) when owner <> session_id ->
        let id = Option.get id in
        ( state,
          Error
            ("Prompt message ID conflicts with an existing durable record: "
            ^ id),
          false )
    | Some (_, item) -> (state, Ok item, false)
    | None ->
        let item =
          {
            id = (match id with Some id -> id | None -> generated_id);
            session_id;
            text;
            delivery;
            seq = state.next_seq;
            time_created = now_ms;
          }
        in
        ( { state with inbox = state.inbox @ [ item ];
                       next_seq = state.next_seq + 1 },
          Ok item,
          true )

let pending state session_id =
  List.filter (fun (item : inbox_item) -> item.session_id = session_id) state.inbox

let set_delivery state ~session_id ~id delivery =
  match find_inbox state id with
  | Some item when item.session_id = session_id ->
      let inbox =
        List.map
          (fun it -> if it.id = id then { it with delivery } else it)
          state.inbox
      in
      ({ state with inbox }, true)
  | _ -> (state, false)

let steer state ~session_id ~id = set_delivery state ~session_id ~id Steer
let queue state ~session_id ~id = set_delivery state ~session_id ~id Queue

let promotable state session_id ~reach_queue =
  let items = pending state session_id in
  let steers = List.filter (fun (item : inbox_item) -> item.delivery = Steer) items in
  if steers <> [] then steers
  else if reach_queue then
    match List.find_opt (fun (item : inbox_item) -> item.delivery = Queue) items with
    | Some item -> [ item ]
    | None -> []
  else []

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
  let steers =
    List.filter (fun (item : plan_item) -> item.delivery = Steer) pending
  in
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
        match
        List.find_opt (fun (item : plan_item) -> item.delivery = Queue) pending
      with
        | None -> Empty
        | Some queued ->
            if is_prompt queued then
              if reach = Input_reach then Promote [ queued ] else Parked
            else if reach = Steer_reach then Parked
            else Control queued)

type position = Fresh of bool | Between_turns | Continue of int
type promotable_kind = Promotable_input | Promotable_steer

let reach_of position entering promotable =
  match position with
  | Continue _ -> if entering then Control_reach else Steer_reach
  | Fresh _ | Between_turns ->
      if promotable = Promotable_steer then Control_reach else Input_reach

let is_active state session_id = List.mem_assoc session_id state.active

let interrupted state session_id =
  match List.assoc_opt session_id state.active with
  | Some flag -> flag
  | None -> false

let interrupt state session_id =
  match List.assoc_opt session_id state.active with
  | None -> (state, false)
  | Some true -> (state, false)
  | Some false ->
      ( {
          state with
          active =
            List.map
              (fun (id, flag) -> if id = session_id then (id, true) else (id, flag))
              state.active;
        },
        true )

let begin_active state session_id =
  if is_active state session_id then
    {
      state with
      active =
        List.map
          (fun (id, flag) -> if id = session_id then (id, false) else (id, flag))
          state.active;
    }
  else { state with active = state.active @ [ (session_id, false) ] }

let end_active state session_id =
  { state with active = List.remove_assoc session_id state.active }

(* ---- retry policy ---- *)

let retry_after_max_ms = 15 * 60 * 1000
let max_retries = 10
let max_timeout_retries = 3
let unreachable_window_ms = 60 * 60 * 1000
let unreachable_gap_max_ms = 30_000

let unreachable_codes =
  [ "ENOTFOUND"; "EAI_AGAIN"; "ENETUNREACH"; "EHOSTUNREACH"; "ENETDOWN" ]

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

let retry_delay_ms ~jitter ~retry_index (error : provider_error) =
  let base = if retry_index >= 3 then 10_000 else 2000 lsl retry_index in
  let jittered = int_of_float (Float.ceil (float_of_int base *. jitter)) in
  match (error.error.type_, error.error.retry_after_ms) with
  | ( ("rate-limit" | "provider.rate-limit" | "internal"
      | "provider.internal"),
      Some retry_after ) ->
      max jittered (min retry_after retry_after_max_ms)
  | _ -> jittered

type retry_state = {
  general : int;
  timeouts : int;
  unreachable_waited_ms : int;
  unreachable_started_ms : int option;
  unreachable_count : int;
}

let fresh_retry_state =
  {
    general = 0;
    timeouts = 0;
    unreachable_waited_ms = 0;
    unreachable_started_ms = None;
    unreachable_count = 0;
  }

type retry_policy_decision = { delay_ms : int; retry : bool }

let unreachable_delay_ms ~jitter count =
  let base =
    if count >= 4 then unreachable_gap_max_ms else 2000 lsl count
  in
  min unreachable_gap_max_ms
    (int_of_float (Float.ceil (float_of_int base *. jitter)))

let retry_policy_decision state (error : provider_error) ~jitter ~now_ms =
  if is_certificate_failure error then (state, None)
  else if error.retryable && is_unreachable error then
    let started, state =
      match state.unreachable_started_ms with
      | Some started -> (started, state)
      | None -> (now_ms, { state with unreachable_started_ms = Some now_ms })
    in
    if now_ms - started >= unreachable_window_ms then (state, None)
    else
      let delay = unreachable_delay_ms ~jitter state.unreachable_count in
      ( {
          state with
          unreachable_count = state.unreachable_count + 1;
          unreachable_waited_ms = state.unreachable_waited_ms + delay;
        },
        Some
          { delay_ms = delay; retry = state.timeouts <= max_timeout_retries } )
  else if state.general >= max_retries then (state, None)
  else
    let general = state.general + 1 in
    let timeouts =
      if error.error.type_ = "timeout" then state.timeouts + 1
      else state.timeouts
    in
    ( { state with general; timeouts },
      Some
        {
          delay_ms = retry_delay_ms ~jitter ~retry_index:(general - 1) error;
          retry = error.retryable && timeouts <= max_timeout_retries;
        } )

let retry_decision state error ~jitter ~now_ms =
  match retry_policy_decision state error ~jitter ~now_ms with
  | state, Some { delay_ms; retry = true } -> (state, Some delay_ms)
  | state, _ -> (state, None)

let apply_retry_hook ~delay_ms hook =
  match hook with
  | None -> None
  | Some delay ->
      if Float.is_finite delay && delay >= 0. then
        Some (int_of_float (Float.ceil delay))
      else Some delay_ms

let not_sent_codes = [ "ECONNREFUSED"; "ENOTFOUND"; "EAI_AGAIN" ]

let not_run (error : provider_error) =
  let hint =
    match error.http with
    | Some http when http.status >= 400 ->
        List.assoc_opt "x-should-retry" http.headers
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

type one_shot_action = Retry of int | Settle

let one_shot_decide state ~retries error ~jitter ~now_ms =
  match
    retry_policy_decision state
      { error with retryable = not_run error }
      ~jitter ~now_ms
  with
  | state, Some { delay_ms; retry = true } when retries < one_shot_retries ->
      (state, Retry delay_ms)
  | state, _ -> (state, Settle)

(* Message.truncate_title (lib/message.ml) *)
let truncate_title value =
  let units = ref 0 in
  let cut = ref None in
  let i = ref 0 in
  let n = String.length value in
  while !i < n do
    let byte = Char.code value.[!i] in
    let len, width =
      if byte < 0x80 then (1, 1)
      else if byte < 0xe0 then (2, 1)
      else if byte < 0xf0 then (3, 1)
      else (4, 2)
    in
    if !units + width > 97 && !cut = None then cut := Some !i;
    units := !units + width;
    i := !i + min len (n - !i)
  done;
  if !units <= 100 then value
  else
    match !cut with
    | Some index -> String.sub value 0 index ^ "..."
    | None -> value ^ "..."

let maybe_generate_title_decide ~parent_id ~is_exact_root_fallback
    ~has_title_provider ~generated =
  match (parent_id, has_title_provider) with
  | None, true when is_exact_root_fallback -> (
      match generated with
      | Some raw ->
          let title = truncate_title (String.trim raw) in
          if title <> "" then Some title else None
      | None -> None)
  | _ -> None

let agent_default_id = "build" (* Agent.default_id, lib/agent.ml *)

let agent_of_decide ~session_agent ~known_agent_ids =
  let id = Option.value session_agent ~default:agent_default_id in
  if List.mem id known_agent_ids then Ok id
  else Error ("Agent not found: " ^ id)

type model_ref = { id : string; provider_id : string; variant : string option }

let model_of = function
  | Some model -> model
  | None -> { id = ""; provider_id = ""; variant = None }

type content_item = Tool_content of string | Other_content of string
type settled = { call_id : string; content : content_item }

let settled_content content settled =
  List.map
    (function
      | Tool_content id as item -> (
          match List.find_opt (fun s -> s.call_id = id) settled with
          | Some s -> s.content
          | None -> item)
      | item -> item)
    content

let last_step ~agent_steps ~step =
  match agent_steps with Some max -> step >= max | None -> false

type attempt_action =
  | Attempt_interrupted
  | Attempt_events
  | Attempt_failed of message_error
  | Attempt_retry of {
      session_id : string;
      attempt : int;
      delay_ms : int;
      error : message_error;
    }

let attempt_decide ~interrupted_flag ~session_id ~attempt ~provider_result
    retry_state ~jitter ~now_ms =
  if interrupted_flag then (retry_state, Attempt_interrupted)
  else
    match provider_result with
    | Ok _ -> (retry_state, Attempt_events)
    | Error error -> (
        match retry_decision retry_state error ~jitter ~now_ms with
        | state, None -> (state, Attempt_failed error.error)
        | state, Some delay_ms ->
            ( state,
              Attempt_retry
                {
                  session_id;
                  attempt = attempt + 1;
                  delay_ms;
                  error = error.error;
                } ))

type drain_action =
  | Drain_error of string
  | Drain_busy
  | Drain_no_work
  | Drain_promote of inbox_item list

let drain_decide state ~session_exists ~session_id ~reach_queue =
  if not session_exists then (state, Drain_error (session_not_found session_id))
  else if is_active state session_id then (state, Drain_busy)
  else
    let promoted = promotable state session_id ~reach_queue in
    if promoted = [] then (state, Drain_no_work)
    else
      let inbox =
        List.filter
          (fun item ->
            not
              (List.exists
                 (fun p -> p.seq = item.seq && p.id = item.id)
                 promoted))
          state.inbox
      in
      (begin_active { state with inbox } session_id, Drain_promote promoted)

type step_action =
  | Step_interrupted
  | Step_declined
  | Step_continue
  | Step_succeeded

let step_decide ~interrupted_flag ~declined ~needs_continuation =
  if interrupted_flag then Step_interrupted
  else if declined then Step_declined
  else if needs_continuation then Step_continue
  else Step_succeeded

(* ---- canonical printing ---- *)

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let line label body = Printf.printf "%s%s\n" label (esc body)
let boolean b = if b then "true" else "false"
let opt_str = function Some s -> s | None -> "-"
let opt_num = function Some n -> string_of_int n | None -> "-"
let list_str items = "[" ^ String.concat "," items ^ "]"

let err_canon (e : message_error) =
  Printf.sprintf "%s|%s|%s|%s" e.type_ e.message (opt_num e.status)
    (opt_num e.retry_after_ms)

let merr type_ message =
  { type_; message; status = None; retry_after_ms = None }

let perr type_ message = provider_error (merr type_ message)

let perr_full type_ message ~status ~retry_after_ms ~code ~retryable
    ~delivery =
  provider_error ?code ~retryable ?delivery
    { type_; message; status; retry_after_ms }

let item_canon (item : inbox_item) =
  Printf.sprintf "%s|%s|%s|%s|%d|%d" item.id item.session_id item.text
    (delivery_to_string item.delivery) item.seq item.time_created

let items_canon items = list_str (List.map item_canon items)

let state_canon state =
  Printf.sprintf "inbox=%s active=%s next=%d" (items_canon state.inbox)
    (list_str
       (List.map
          (fun (id, flag) -> id ^ ":" ^ if flag then "1" else "0")
          state.active))
    state.next_seq

let retry_state_canon s =
  Printf.sprintf "g=%d t=%d waited=%d started=%s count=%d" s.general s.timeouts
    s.unreachable_waited_ms (opt_num s.unreachable_started_ms)
    s.unreachable_count

let () =
  line "delivery steer=" (delivery_to_string Steer);
  line "delivery queue=" (delivery_to_string Queue);
  line "delivery of steer="
    (opt_str (Option.map delivery_to_string (delivery_of_string "steer")));
  line "delivery of queue="
    (opt_str (Option.map delivery_to_string (delivery_of_string "queue")));
  line "delivery of bad="
    (opt_str (Option.map delivery_to_string (delivery_of_string "later")));
  line "outcome succeeded=" (outcome_to_string Succeeded);
  line "outcome failed=" (outcome_to_string (Failed (merr "x" "y")));
  line "outcome interrupted=" (outcome_to_string Interrupted);
  line "outcome declined=" (outcome_to_string Declined);
  line "outcome busy=" (outcome_to_string Busy);
  line "outcome no-work=" (outcome_to_string No_work);
  line "not-found=" (session_not_found "ses_1");
  line "reach steer=" (reach_to_string Steer_reach);
  line "reach control=" (reach_to_string Control_reach);
  line "reach input=" (reach_to_string Input_reach);
  line "const retry-after-max=" (string_of_int retry_after_max_ms);
  line "const max-retries=" (string_of_int max_retries);
  line "const max-timeout=" (string_of_int max_timeout_retries);
  line "const unreachable-window=" (string_of_int unreachable_window_ms);
  line "const unreachable-gap=" (string_of_int unreachable_gap_max_ms);
  line "const one-shot=" (string_of_int one_shot_retries);
  line "unreachable-codes=" (list_str unreachable_codes);
  line "not-sent-codes=" (list_str not_sent_codes);
  line "hook-names="
    (list_str
       [
         "question_ask"; "subagent_handler"; "websearch_handler";
         "todo_enabled"; "full_codemode"; "skill_resolve";
         "instruction_discover"; "wait_handler"; "cancel_handler";
         "env_secret_handler"; "shell_env"; "redactor"; "namespace_handler";
         "media_handler"; "cd_handler"; "classify_handler";
       ]);
  line "no-hooks="
    (list_str
       [
         "false"; "false"; "false"; "-"; "false"; "false"; "false"; "false";
         "false"; "false"; "false"; "false"; "false"; "false"; "false";
         "false";
       ]);
  line "agent-default=" agent_default_id;
  (* admit a *)
  let admit_show label (state, result, event) =
    let body =
      match result with
      | Ok item -> "ok:" ^ item_canon item
      | Error e -> "err:" ^ e
    in
    line label
      (body ^ " event=" ^ boolean event ^ " " ^ state_canon state);
    state
  in
  let state = fresh_state in
  let state =
    admit_show "admit not-found="
      (admit_decide state ~session_exists:false ~session_id:"ses_1"
         ~id:"msg_1" ~delivery:Steer ~history_owner:None
         ~generated_id:"msg_gen" ~now_ms:1000 "hello")
  in
  let state =
    admit_show "admit new="
      (admit_decide state ~session_exists:true ~session_id:"ses_1" ~id:"msg_1"
         ~delivery:Steer ~history_owner:None ~generated_id:"msg_gen"
         ~now_ms:1000 "hello")
  in
  let state =
    admit_show "admit idempotent="
      (admit_decide state ~session_exists:true ~session_id:"ses_1" ~id:"msg_1"
         ~delivery:Queue ~history_owner:None ~generated_id:"msg_gen"
         ~now_ms:2000 "changed")
  in
  let state =
    admit_show "admit conflict="
      (admit_decide state ~session_exists:true ~session_id:"ses_2" ~id:"msg_1"
         ~delivery:Steer ~history_owner:None ~generated_id:"msg_gen"
         ~now_ms:2000 "hello")
  in
  line "pending ses_1=" (items_canon (pending state "ses_1"));
  line "pending ses_2=" (items_canon (pending state "ses_2"));
  line "find msg_1="
    (opt_str (Option.map item_canon (find_inbox state "msg_1")));
  line "find missing="
    (opt_str (Option.map item_canon (find_inbox state "msg_x")));
  (* admit b *)
  let history =
    Some { owner = "ses_1"; text = "old prompt"; time_created = 500 }
  in
  let state = fresh_state in
  let state =
    admit_show "admit history="
      (admit_decide state ~session_exists:true ~session_id:"ses_1"
         ~id:"msg_old" ~delivery:Queue ~history_owner:history
         ~generated_id:"msg_gen" ~now_ms:1000 "new text")
  in
  let state =
    admit_show "admit history-conflict="
      (admit_decide state ~session_exists:true ~session_id:"ses_2"
         ~id:"msg_old" ~delivery:Steer ~history_owner:history
         ~generated_id:"msg_gen" ~now_ms:1000 "new text")
  in
  let state =
    admit_show "admit generated="
      (admit_decide state ~session_exists:true ~session_id:"ses_1"
         ~delivery:Queue ~history_owner:None ~generated_id:"msg_gen1"
         ~now_ms:3000 "queued one")
  in
  let state =
    admit_show "admit second="
      (admit_decide state ~session_exists:true ~session_id:"ses_1" ~id:"msg_2"
         ~delivery:Steer ~history_owner:None ~generated_id:"msg_gen2"
         ~now_ms:4000 "steer one")
  in
  line "promotable steers="
    (items_canon (promotable state "ses_1" ~reach_queue:true));
  (* delivery / promotable *)
  let seeded_state () =
    let s1, _, _ =
      admit_decide fresh_state ~session_exists:true ~session_id:"ses_1"
        ~id:"msg_q1" ~delivery:Queue ~history_owner:None ~generated_id:"g"
        ~now_ms:100 "q1"
    in
    let s2, _, _ =
      admit_decide s1 ~session_exists:true ~session_id:"ses_1" ~id:"msg_q2"
        ~delivery:Queue ~history_owner:None ~generated_id:"g" ~now_ms:200 "q2"
    in
    let s3, _, _ =
      admit_decide s2 ~session_exists:true ~session_id:"ses_2" ~id:"msg_s1"
        ~delivery:Steer ~history_owner:None ~generated_id:"g" ~now_ms:300 "s1"
    in
    s3
  in
  let set_delivery_show label (state, changed) =
    line label (boolean changed ^ " " ^ state_canon state);
    state
  in
  let state = seeded_state () in
  line "seeded=" (state_canon state);
  line "promotable queue-reach="
    (items_canon (promotable state "ses_1" ~reach_queue:true));
  line "promotable no-reach="
    (items_canon (promotable state "ses_1" ~reach_queue:false));
  line "promotable other="
    (items_canon (promotable state "ses_2" ~reach_queue:false));
  let state =
    set_delivery_show "steer q2=" (steer state ~session_id:"ses_1" ~id:"msg_q2")
  in
  line "promotable after-steer="
    (items_canon (promotable state "ses_1" ~reach_queue:false));
  let state =
    set_delivery_show "queue wrong-session="
      (queue state ~session_id:"ses_2" ~id:"msg_q2")
  in
  let state =
    set_delivery_show "queue missing="
      (queue state ~session_id:"ses_1" ~id:"msg_x")
  in
  let state =
    set_delivery_show "queue q2=" (queue state ~session_id:"ses_1" ~id:"msg_q2")
  in
  line "promotable final="
    (items_canon (promotable state "ses_1" ~reach_queue:true));
  (* plan *)
  let pi plan_id kind delivery = { plan_id; kind; delivery } in
  let boundary_canon = function
    | Empty -> "empty"
    | Parked -> "parked"
    | Promote items ->
        "promote:" ^ list_str (List.map (fun i -> i.plan_id) items)
    | Control item -> "control:" ^ item.plan_id
  in
  line "plan empty=" (boundary_canon (plan [] Input_reach));
  line "plan steers="
    (boundary_canon
       (plan
          [ pi "a" User Steer; pi "b" Synthetic Steer; pi "c" User Queue ]
          Steer_reach));
  line "plan compaction-first="
    (boundary_canon
       (plan [ pi "a" User Steer; pi "k" Compaction Steer ] Steer_reach));
  line "plan move-after-prompt="
    (boundary_canon
       (plan
          [ pi "a" User Steer; pi "m" Move Steer; pi "b" User Steer ]
          Steer_reach));
  line "plan move-first="
    (boundary_canon
       (plan [ pi "m" Move Steer; pi "a" User Steer ] Steer_reach));
  line "plan compaction-alone="
    (boundary_canon (plan [ pi "k" Compaction Steer ] Steer_reach));
  line "plan queued-input="
    (boundary_canon (plan [ pi "q" User Queue ] Input_reach));
  line "plan queued-steer="
    (boundary_canon (plan [ pi "q" User Queue ] Steer_reach));
  line "plan queued-control="
    (boundary_canon (plan [ pi "q" User Queue ] Control_reach));
  line "plan queued-compact-steer="
    (boundary_canon (plan [ pi "k" Compaction Queue ] Steer_reach));
  line "plan queued-compact-control="
    (boundary_canon (plan [ pi "k" Compaction Queue ] Control_reach));
  line "plan queued-compact-input="
    (boundary_canon (plan [ pi "k" Compaction Queue ] Input_reach));
  line "plan queued-move-first="
    (boundary_canon
       (plan [ pi "m" Move Queue; pi "q" User Queue ] Input_reach));
  line "plan steer-beats-queue="
    (boundary_canon
       (plan [ pi "q" Synthetic Queue; pi "a" User Steer ] Input_reach));
  line "is-prompt user=" (boolean (is_prompt (pi "a" User Steer)));
  line "is-prompt move=" (boolean (is_prompt (pi "a" Move Steer)));
  line "is-control compaction="
    (boolean (is_control (pi "a" Compaction Steer)));
  (* reach / active *)
  line "reach continue-entering="
    (reach_to_string (reach_of (Continue 2) true Promotable_input));
  line "reach continue="
    (reach_to_string (reach_of (Continue 2) false Promotable_steer));
  line "reach fresh-steer="
    (reach_to_string (reach_of (Fresh true) false Promotable_steer));
  line "reach fresh-input="
    (reach_to_string (reach_of (Fresh false) true Promotable_input));
  line "reach between-steer="
    (reach_to_string (reach_of Between_turns false Promotable_steer));
  line "reach between-input="
    (reach_to_string (reach_of Between_turns false Promotable_input));
  let state = fresh_state in
  line "active idle=" (boolean (is_active state "ses_1"));
  let state, accepted = interrupt state "ses_1" in
  line "interrupt idle=" (boolean accepted ^ " " ^ state_canon state);
  let state = begin_active state "ses_1" in
  line "active begun="
    (boolean (is_active state "ses_1") ^ " " ^ state_canon state);
  let state, accepted = interrupt state "ses_1" in
  line "interrupt active=" (boolean accepted ^ " " ^ state_canon state);
  line "interrupted=" (boolean (interrupted state "ses_1"));
  let state, accepted = interrupt state "ses_1" in
  line "interrupt again=" (boolean accepted ^ " " ^ state_canon state);
  let state = end_active state "ses_1" in
  line "active ended="
    (boolean (is_active state "ses_1") ^ " " ^ state_canon state);
  line "interrupted idle=" (boolean (interrupted state "ses_1"));
  (* classify *)
  line "network network=" (boolean (is_network_class "network"));
  line "network transport=" (boolean (is_network_class "provider.transport"));
  line "network other=" (boolean (is_network_class "timeout"));
  let full = perr_full in
  line "unreachable code="
    (boolean
       (is_unreachable
          (full "network" "dns" ~status:None ~retry_after_ms:None
             ~code:(Some "ENOTFOUND") ~retryable:true ~delivery:None)));
  line "unreachable transport="
    (boolean
       (is_unreachable
          (full "provider.transport" "dns" ~status:None ~retry_after_ms:None
             ~code:(Some "EAI_AGAIN") ~retryable:true ~delivery:None)));
  line "unreachable other-code="
    (boolean
       (is_unreachable
          (full "network" "refused" ~status:None ~retry_after_ms:None
             ~code:(Some "ECONNREFUSED") ~retryable:true ~delivery:None)));
  line "unreachable no-code=" (boolean (is_unreachable (perr "network" "dns")));
  line "unreachable wrong-type="
    (boolean
       (is_unreachable
          (full "internal" "dns" ~status:None ~retry_after_ms:None
             ~code:(Some "ENOTFOUND") ~retryable:true ~delivery:None)));
  line "contains empty=" (boolean (contains_ci "abc" ""));
  line "contains ci="
    (boolean (contains_ci "Self-Signed Certificate" "self-signed"));
  line "contains no=" (boolean (contains_ci "abc" "abcd"));
  line "cert code="
    (boolean
       (is_certificate_failure
          (full "network" "tls" ~status:None ~retry_after_ms:None
             ~code:(Some "CERT_HAS_EXPIRED") ~retryable:true ~delivery:None)));
  line "cert message="
    (boolean
       (is_certificate_failure
          (perr "provider.transport" "certificate verify failed")));
  line "cert self-signed="
    (boolean
       (is_certificate_failure
          (perr "network" "self-signed certificate in chain")));
  line "cert clean="
    (boolean
       (is_certificate_failure
          (full "network" "connection reset" ~status:None
             ~retry_after_ms:None ~code:(Some "ECONNRESET") ~retryable:true
             ~delivery:None)));
  line "cert wrong-type="
    (boolean
       (is_certificate_failure (perr "internal" "certificate verify failed")));
  (* retry delay *)
  let e = perr "internal" "boom" in
  let delay label jitter retry_index error =
    line label (string_of_int (retry_delay_ms ~jitter ~retry_index error))
  in
  delay "delay idx0=" 1.0 0 e;
  delay "delay idx1=" 1.0 1 e;
  delay "delay idx2=" 1.0 2 e;
  delay "delay idx3=" 1.0 3 e;
  delay "delay idx9=" 1.0 9 e;
  delay "delay jitter-low=" 0.8 0 e;
  delay "delay jitter-high=" 1.2 0 e;
  delay "delay jitter-ceil=" 0.85 1 e;
  delay "delay retry-after=" 1.0 0
    (full "rate-limit" "slow" ~status:None ~retry_after_ms:(Some 30000)
       ~code:None ~retryable:true ~delivery:None);
  delay "delay retry-after-floor=" 1.2 3
    (full "provider.rate-limit" "slow" ~status:None
       ~retry_after_ms:(Some 5000) ~code:None ~retryable:true ~delivery:None);
  delay "delay retry-after-cap=" 1.0 0
    (full "internal" "slow" ~status:None ~retry_after_ms:(Some 99999999)
       ~code:None ~retryable:true ~delivery:None);
  delay "delay retry-after-quota=" 1.0 0
    (full "quota" "slow" ~status:None ~retry_after_ms:(Some 30000) ~code:None
       ~retryable:true ~delivery:None);
  delay "delay retry-after-timeout=" 1.0 0
    (full "timeout" "slow" ~status:None ~retry_after_ms:(Some 30000)
       ~code:None ~retryable:true ~delivery:None);
  line "unreachable-delay 0="
    (string_of_int (unreachable_delay_ms ~jitter:1.0 0));
  line "unreachable-delay 3="
    (string_of_int (unreachable_delay_ms ~jitter:1.0 3));
  line "unreachable-delay 4="
    (string_of_int (unreachable_delay_ms ~jitter:1.0 4));
  line "unreachable-delay cap="
    (string_of_int (unreachable_delay_ms ~jitter:1.2 9));
  line "unreachable-delay jitter="
    (string_of_int (unreachable_delay_ms ~jitter:0.8 2));
  (* retry policy *)
  let policy_show label (state, decision) =
    let body =
      match decision with
      | Some d ->
          Printf.sprintf "delay=%d retry=%s" d.delay_ms (boolean d.retry)
      | None -> "none"
    in
    line label (body ^ " " ^ retry_state_canon state);
    state
  in
  let retryable_internal =
    full "internal" "boom" ~status:None ~retry_after_ms:None ~code:None
      ~retryable:true ~delivery:None
  in
  let state = fresh_retry_state in
  let state =
    policy_show "policy retryable="
      (retry_policy_decision state retryable_internal ~jitter:1.0 ~now_ms:0)
  in
  let state =
    policy_show "policy unretryable="
      (retry_policy_decision state (perr "internal" "boom") ~jitter:1.0
         ~now_ms:0)
  in
  let state =
    policy_show "policy cert="
      (retry_policy_decision state
         (perr "network" "certificate verify failed")
         ~jitter:1.0 ~now_ms:0)
  in
  let state, delay =
    retry_decision state retryable_internal ~jitter:1.0 ~now_ms:0
  in
  line "decision delay=" (opt_num delay ^ " " ^ retry_state_canon state);
  let state, delay =
    retry_decision state (perr "internal" "boom") ~jitter:1.0 ~now_ms:0
  in
  line "decision none=" (opt_num delay ^ " " ^ retry_state_canon state);
  ignore state;
  let timeout_error =
    full "timeout" "slow" ~status:None ~retry_after_ms:None ~code:None
      ~retryable:true ~delivery:None
  in
  let state = fresh_retry_state in
  let state =
    List.fold_left
      (fun state i ->
        policy_show
          (Printf.sprintf "timeout %d=" i)
          (retry_policy_decision state timeout_error ~jitter:1.0 ~now_ms:0))
      state [ 1; 2; 3; 4; 5 ]
  in
  ignore state;
  let state = fresh_retry_state in
  let state =
    List.fold_left
      (fun state _ ->
        policy_show "exhaust="
          (retry_policy_decision state retryable_internal ~jitter:1.0
             ~now_ms:0))
      state
      (List.init 11 (fun i -> i))
  in
  ignore state;
  let unreachable_error =
    full "network" "dns" ~status:None ~retry_after_ms:None
      ~code:(Some "ENOTFOUND") ~retryable:true ~delivery:None
  in
  let state = fresh_retry_state in
  let state =
    policy_show "unreachable 1="
      (retry_policy_decision state unreachable_error ~jitter:1.0 ~now_ms:10000)
  in
  let state =
    policy_show "unreachable 2="
      (retry_policy_decision state unreachable_error ~jitter:1.0 ~now_ms:20000)
  in
  let state =
    policy_show "unreachable window="
      (retry_policy_decision state unreachable_error ~jitter:1.0
         ~now_ms:(10000 + 3600000))
  in
  ignore state;
  let state = fresh_retry_state in
  let state =
    policy_show "unreachable unproposed="
      (retry_policy_decision state
         (full "network" "dns" ~status:None ~retry_after_ms:None
            ~code:(Some "ENOTFOUND") ~retryable:false ~delivery:None)
         ~jitter:1.0 ~now_ms:10000)
  in
  let state =
    policy_show "unreachable then-general="
      (retry_policy_decision state retryable_internal ~jitter:1.0 ~now_ms:20000)
  in
  ignore state;
  (* hook / not_run *)
  line "hook refuse=" (opt_num (apply_retry_hook ~delay_ms:2000 None));
  line "hook override="
    (opt_num (apply_retry_hook ~delay_ms:2000 (Some 1500.2)));
  line "hook zero=" (opt_num (apply_retry_hook ~delay_ms:2000 (Some 0.0)));
  line "hook negative="
    (opt_num (apply_retry_hook ~delay_ms:2000 (Some (-5.0))));
  line "hook inf="
    (opt_num (apply_retry_hook ~delay_ms:2000 (Some Float.infinity)));
  line "hook nan=" (opt_num (apply_retry_hook ~delay_ms:2000 (Some Float.nan)));
  line "hook neg-zero="
    (opt_num (apply_retry_hook ~delay_ms:2000 (Some (-0.0))));
  let http_err status hint type_ =
    provider_error
      ~http:
        {
          url = "https://example.com";
          status;
          headers =
            (match hint with
             | Some h -> [ ("x-should-retry", h) ]
             | None -> []);
        }
      (merr type_ "boom")
  in
  line "notrun hint-true="
    (boolean (not_run (http_err 500 (Some "true") "internal")));
  line "notrun hint-false="
    (boolean (not_run (http_err 503 (Some "false") "internal")));
  line "notrun hint-low-status="
    (boolean (not_run (http_err 200 (Some "true") "internal")));
  line "notrun hint-other="
    (boolean (not_run (http_err 500 (Some "yes") "rate-limit")));
  line "notrun rate-limit=" (boolean (not_run (perr "rate-limit" "slow")));
  line "notrun provider-rate-limit="
    (boolean (not_run (perr "provider.rate-limit" "slow")));
  line "notrun internal-503="
    (boolean
       (not_run
          (full "internal" "boom" ~status:(Some 503) ~retry_after_ms:None
             ~code:None ~retryable:false ~delivery:None)));
  line "notrun internal-529="
    (boolean
       (not_run
          (full "provider.internal" "boom" ~status:(Some 529)
             ~retry_after_ms:None ~code:None ~retryable:false ~delivery:None)));
  line "notrun internal-500="
    (boolean
       (not_run
          (full "internal" "boom" ~status:(Some 500) ~retry_after_ms:None
             ~code:None ~retryable:false ~delivery:None)));
  line "notrun internal-none=" (boolean (not_run (perr "internal" "boom")));
  line "notrun not-sent="
    (boolean
       (not_run
          (full "network" "boom" ~status:None ~retry_after_ms:None ~code:None
             ~retryable:false ~delivery:(Some "not-sent"))));
  line "notrun refused="
    (boolean
       (not_run
          (full "provider.transport" "boom" ~status:None ~retry_after_ms:None
             ~code:(Some "ECONNREFUSED") ~retryable:false ~delivery:None)));
  line "notrun enetunreach="
    (boolean
       (not_run
          (full "network" "boom" ~status:None ~retry_after_ms:None
             ~code:(Some "ENETUNREACH") ~retryable:false ~delivery:None)));
  line "notrun sent="
    (boolean
       (not_run
          (full "network" "boom" ~status:None ~retry_after_ms:None
             ~code:(Some "ECONNRESET") ~retryable:false
             ~delivery:(Some "sent"))));
  line "notrun unknown=" (boolean (not_run (perr "timeout" "slow")));
  (* one-shot *)
  let one_shot_show label (state, action) =
    let body =
      match action with
      | Retry delay -> "retry:" ^ string_of_int delay
      | Settle -> "settle"
    in
    line label (body ^ " " ^ retry_state_canon state);
    state
  in
  let e = perr "rate-limit" "slow" in
  let state = fresh_retry_state in
  let state =
    List.fold_left
      (fun state retries ->
        one_shot_show
          (Printf.sprintf "oneshot %d=" retries)
          (one_shot_decide state ~retries e ~jitter:1.0 ~now_ms:0))
      state [ 0; 1; 2; 3 ]
  in
  ignore state;
  let state = fresh_retry_state in
  let state =
    one_shot_show "oneshot ran="
      (one_shot_decide state ~retries:0
         (full "internal" "boom" ~status:(Some 500) ~retry_after_ms:None
            ~code:None ~retryable:false ~delivery:None)
         ~jitter:1.0 ~now_ms:0)
  in
  let state =
    one_shot_show "oneshot cert="
      (one_shot_decide state ~retries:0
         (perr "network" "certificate verify failed")
         ~jitter:1.0 ~now_ms:0)
  in
  ignore state;
  (* title *)
  let repeat s n = String.concat "" (List.init n (fun _ -> s)) in
  line "title short=" (truncate_title "hello");
  line "title exact100=" (truncate_title (repeat "a" 100));
  line "title 101=" (truncate_title (repeat "a" 101));
  line "title emoji60=" (truncate_title (repeat "😀" 60));
  line "title euro101=" (truncate_title (repeat "€" 101));
  line "title mixed=" (truncate_title (repeat "a" 96 ^ repeat "😀" 3));
  let maybe label ~parent_id ~is_exact_root_fallback ~has_title_provider
      ~generated =
    line label
      (opt_str
         (maybe_generate_title_decide ~parent_id ~is_exact_root_fallback
            ~has_title_provider ~generated))
  in
  maybe "maybe ok=" ~parent_id:None ~is_exact_root_fallback:true
    ~has_title_provider:true ~generated:(Some "  My Title  ");
  maybe "maybe parent=" ~parent_id:(Some "ses_parent")
    ~is_exact_root_fallback:true ~has_title_provider:true
    ~generated:(Some "My Title");
  maybe "maybe not-fallback=" ~parent_id:None ~is_exact_root_fallback:false
    ~has_title_provider:true ~generated:(Some "My Title");
  maybe "maybe no-provider=" ~parent_id:None ~is_exact_root_fallback:true
    ~has_title_provider:false ~generated:(Some "My Title");
  maybe "maybe none=" ~parent_id:None ~is_exact_root_fallback:true
    ~has_title_provider:true ~generated:None;
  maybe "maybe blank=" ~parent_id:None ~is_exact_root_fallback:true
    ~has_title_provider:true ~generated:(Some "   ");
  maybe "maybe long=" ~parent_id:None ~is_exact_root_fallback:true
    ~has_title_provider:true ~generated:(Some (repeat "b" 120));
  (* agent / model / settled *)
  let known = [ "build"; "plan" ] in
  let agent label session_agent =
    line label
      (match agent_of_decide ~session_agent ~known_agent_ids:known with
       | Ok id -> "ok:" ^ id
       | Error e -> "err:" ^ e)
  in
  agent "agent default=" None;
  agent "agent known=" (Some "plan");
  agent "agent unknown=" (Some "nope");
  let model_canon m =
    m.id ^ "|" ^ m.provider_id ^ "|" ^ opt_str m.variant
  in
  line "model default=" (model_canon (model_of None));
  line "model some="
    (model_canon
       (model_of (Some { id = "m1"; provider_id = "p1"; variant = Some "high" })));
  let settled_out =
    settled_content
      [
        Other_content "text:hi";
        Tool_content "call_1";
        Tool_content "call_2";
      ]
      [
        { call_id = "call_1"; content = Other_content "tool-result:done" };
        { call_id = "call_1"; content = Other_content "tool-result:second" };
      ]
  in
  line "settled="
    (list_str
       (List.map
          (function
            | Tool_content id -> "tool:" ^ id
            | Other_content tag -> tag)
          settled_out));
  line "last-step none="
    (boolean (last_step ~agent_steps:None ~step:99));
  line "last-step under="
    (boolean (last_step ~agent_steps:(Some 3) ~step:2));
  line "last-step at=" (boolean (last_step ~agent_steps:(Some 3) ~step:3));
  line "last-step over=" (boolean (last_step ~agent_steps:(Some 3) ~step:4));
  (* attempt *)
  let attempt_show label (state, action) =
    let body =
      match action with
      | Attempt_interrupted -> "interrupted"
      | Attempt_events -> "events"
      | Attempt_failed e -> "failed:" ^ err_canon e
      | Attempt_retry { session_id; attempt; delay_ms; error } ->
          Printf.sprintf "retry:%s|%d|%d|%s" session_id attempt delay_ms
            (err_canon error)
    in
    line label (body ^ " " ^ retry_state_canon state);
    state
  in
  let state = fresh_retry_state in
  let state =
    attempt_show "attempt interrupted="
      (attempt_decide ~interrupted_flag:true ~session_id:"ses_1" ~attempt:1
         ~provider_result:(Ok true) state ~jitter:1.0 ~now_ms:0)
  in
  let state =
    attempt_show "attempt events="
      (attempt_decide ~interrupted_flag:false ~session_id:"ses_1" ~attempt:1
         ~provider_result:(Ok true) state ~jitter:1.0 ~now_ms:0)
  in
  let state =
    attempt_show "attempt retry="
      (attempt_decide ~interrupted_flag:false ~session_id:"ses_1" ~attempt:1
         ~provider_result:(Error retryable_internal) state ~jitter:1.0
         ~now_ms:0)
  in
  let state =
    attempt_show "attempt failed="
      (attempt_decide ~interrupted_flag:false ~session_id:"ses_1" ~attempt:2
         ~provider_result:(Error (perr "internal" "boom")) state ~jitter:1.0
         ~now_ms:0)
  in
  let state =
    attempt_show "attempt cert="
      (attempt_decide ~interrupted_flag:false ~session_id:"ses_1" ~attempt:1
         ~provider_result:
           (Error
              (full "network" "certificate verify failed" ~status:None
                 ~retry_after_ms:None ~code:None ~retryable:true
                 ~delivery:None))
         state ~jitter:1.0 ~now_ms:0)
  in
  ignore state;
  (* drain *)
  let drain_show label (state, action) =
    let body =
      match action with
      | Drain_error e -> "err:" ^ e
      | Drain_busy -> "busy"
      | Drain_no_work -> "no-work"
      | Drain_promote items -> "promote:" ^ items_canon items
    in
    line label (body ^ " " ^ state_canon state);
    state
  in
  let state = seeded_state () in
  let state =
    drain_show "drain not-found="
      (drain_decide state ~session_exists:false ~session_id:"ses_x"
         ~reach_queue:true)
  in
  let state =
    drain_show "drain promote-queue="
      (drain_decide state ~session_exists:true ~session_id:"ses_1"
         ~reach_queue:true)
  in
  let state =
    drain_show "drain busy="
      (drain_decide state ~session_exists:true ~session_id:"ses_1"
         ~reach_queue:true)
  in
  let state = end_active state "ses_1" in
  line "drain finished=" (state_canon state);
  let state =
    drain_show "drain promote-next="
      (drain_decide state ~session_exists:true ~session_id:"ses_1"
         ~reach_queue:true)
  in
  let state = end_active state "ses_1" in
  let state =
    drain_show "drain no-work="
      (drain_decide state ~session_exists:true ~session_id:"ses_1"
         ~reach_queue:true)
  in
  let state =
    drain_show "drain steer-other="
      (drain_decide state ~session_exists:true ~session_id:"ses_2"
         ~reach_queue:false)
  in
  ignore state;
  (* step / events *)
  let step_canon = function
    | Step_interrupted -> "interrupted"
    | Step_declined -> "declined"
    | Step_continue -> "continue"
    | Step_succeeded -> "succeeded"
  in
  line "step interrupted="
    (step_canon
       (step_decide ~interrupted_flag:true ~declined:true
          ~needs_continuation:true));
  line "step declined="
    (step_canon
       (step_decide ~interrupted_flag:false ~declined:true
          ~needs_continuation:true));
  line "step continue="
    (step_canon
       (step_decide ~interrupted_flag:false ~declined:false
          ~needs_continuation:true));
  line "step succeeded="
    (step_canon
       (step_decide ~interrupted_flag:false ~declined:false
          ~needs_continuation:false));
  (* event kinds: replicated spellings of the SrEvent tags *)
  line "event admitted=" "prompt-admitted";
  line "event promoted=" "prompt-promoted";
  line "event step=" "step-started";
  line "event retry=" "retry-scheduled";
  line "event assistant=" "assistant-message";
  line "event title=" "title-generated";
  line "event idle=" "idle";
  let e =
    provider_error ~code:"RATE" ~raw_message:"raw slow" ~retryable:true
      ~body:"body" ~delivery:"sent"
      {
        type_ = "rate-limit";
        message = "slow";
        status = Some 429;
        retry_after_ms = Some 30000;
      }
  in
  line "provider-error="
    (Printf.sprintf "%s retryable=%s code=%s body=%s raw=%s delivery=%s"
       (err_canon e.error) (boolean e.retryable) (opt_str e.code)
       (opt_str e.body) (opt_str e.raw_message) (opt_str e.delivery));
  line "append-idle=" "ses_1|failed|stream|bad|-|-";
  line "append-idle-ok=" "ses_1|succeeded|-"
