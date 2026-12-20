(* Oracle stub for lib/session_runner.ml: delivery /
   provider_error / boundary plan / reach_of / retry policy,
   verbatim from lib/session_runner.ml. The retry jitter draw
   and clock are scripted (jitter_script pops, default 1.0;
   now reads the Message stub clock) so the differential is
   deterministic; the SLA side injects the same draws into
   sr_retry_policy_decision. *)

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
let jitter_script : float list ref = ref []

let default_jitter () =
  match !jitter_script with
  | value :: rest ->
      jitter_script := rest;
      value
  | [] -> 1.0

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
