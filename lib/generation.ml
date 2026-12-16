(* Generation job polling, aligned with opencode packages/ai
   src/generation.ts (read as text only): Status / Route / Started /
   Poll / polling / wait / resultEvents, including the ProgressEvent
   observation shape and the Timeout reason. The original runs on
   Effect fibers with a clock; here time is a virtual millisecond
   clock advanced explicitly by sleeps, and an interruption is an
   instant on that clock, so the same decisions (poll spacing,
   deadline bounding of polls/sleeps/result, best-effort bounded
   cancel on interrupt, no cancel after a terminal status or on
   timeout) are made deterministically. A route operation that
   never returns is [Hang]. *)

type error = {
  tag : string;
  message : string;
  problem : string option;
  scope : string option;
  timeout_ms : int option;
  retryable : bool;
}

let make_error ~tag ~message ?problem ?scope ?timeout_ms
    ?(retryable = false) () =
  { tag; message; problem; scope; timeout_ms; retryable }

(* Running status fields (generation.ts Status): progress plus the
   provider-defined render/queue/phase fields. *)
type running = {
  progress : float option;
  window : float option;
  total_windows : float option;
  rendered_seconds : float option;
  eta_seconds : float option;
  queue_position : float option;
  queue_wait_seconds : float option;
  phase : string option;
  step : float option;
  total_steps : float option;
  refine_step : float option;
  refine_total : float option;
  preview_urls : string list option;
}

let running ?progress ?window ?total_windows ?rendered_seconds
    ?eta_seconds ?queue_position ?queue_wait_seconds ?phase ?step
    ?total_steps ?refine_step ?refine_total ?preview_urls () =
  {
    progress;
    window;
    total_windows;
    rendered_seconds;
    eta_seconds;
    queue_position;
    queue_wait_seconds;
    phase;
    step;
    total_steps;
    refine_step;
    refine_total;
    preview_urls;
  }

type status =
  | Running of running
  | Completed
  | Failed of error
  | Cancelled
  | Expired

let is_terminal = function Running _ -> false | _ -> true

let status_name = function
  | Running _ -> "running"
  | Completed -> "completed"
  | Failed _ -> "failed"
  | Cancelled -> "cancelled"
  | Expired -> "expired"

(* An operation either answers now or never (Effect.never). *)
type 'a outcome = Ready of 'a | Hang

type 'a route = {
  status : unit -> status outcome;
  result : unit -> ('a, error) result outcome;
  cancel : (unit -> (unit, error) result outcome) option;
}

type 'a started = { id : string; status : status; route : 'a route }

(* --- durations (Effect Duration.Input: a number is milliseconds,
   strings are "<n> <unit>") --- *)

let duration_of_string input =
  let input = String.trim input in
  match String.split_on_char ' ' input |> List.filter (( <> ) "") with
  | [ number ] -> float_of_string_opt number
  | [ number; unit ] -> (
      match float_of_string_opt number with
      | None -> None
      | Some value ->
          let factor =
            match unit with
            | "nanos" | "nano" | "ns" -> Some 1e-6
            | "micros" | "micro" | "us" -> Some 1e-3
            | "millis" | "milli" | "ms" -> Some 1.
            | "seconds" | "second" | "s" -> Some 1000.
            | "minutes" | "minute" | "m" -> Some 60_000.
            | "hours" | "hour" | "h" -> Some 3_600_000.
            | "days" | "day" | "d" -> Some 86_400_000.
            | "weeks" | "week" | "w" -> Some 604_800_000.
            | _ -> None
          in
          Option.map (fun factor -> value *. factor) factor)
  | _ -> None

(* Duration.format, the spellings the timeout message can carry. *)
let format_duration ms =
  let trim value =
    if Float.is_integer value then string_of_int (int_of_float value)
    else
      let text = Printf.sprintf "%.3f" value in
      let rec strip i =
        if i > 0 && text.[i - 1] = '0' then strip (i - 1) else i
      in
      String.sub text 0 (strip (String.length text))
  in
  if ms >= 86_400_000. then trim (ms /. 86_400_000.) ^ "d"
  else if ms >= 3_600_000. then trim (ms /. 3_600_000.) ^ "h"
  else if ms >= 60_000. then trim (ms /. 60_000.) ^ "m"
  else if ms >= 1000. then trim (ms /. 1000.) ^ "s"
  else if ms >= 1. then trim ms ^ "ms"
  else if ms > 0. then trim (ms *. 1000.) ^ "µs"
  else "0"

type polling = { interval_ms : float; timeout_ms : float }

let default_polling = { interval_ms = 5000.; timeout_ms = 600_000. }

(* polling(): parse options.poll before submission; an unparsable
   duration fails as an invalid request naming the field. *)
let polling ?interval ?timeout () =
  let parse name = function
    | None -> Ok None
    | Some input -> (
        match duration_of_string input with
        | Some ms -> Ok (Some ms)
        | None ->
            Error
              (make_error ~tag:"InvalidRequest"
                 ~message:
                   (Printf.sprintf "poll.%s is not a valid duration: %s"
                      name input)
                 ()))
  in
  match (parse "interval" interval, parse "timeout" timeout) with
  | Ok interval, Ok timeout ->
      Ok
        {
          interval_ms =
            Option.value interval ~default:default_polling.interval_ms;
          timeout_ms =
            Option.value timeout ~default:default_polling.timeout_ms;
        }
  | Error error, _ | _, Error error -> Error error

let timeout_error id timeout_ms =
  make_error ~tag:"Timeout"
    ~message:
      (Printf.sprintf "Generation %s did not finish within %s" id
         (format_duration timeout_ms))
    ~scope:"poll"
    ~timeout_ms:
      (int_of_float (Float.ceil (max 0. timeout_ms)))
    ~retryable:false ()

(* ProgressEvent observation: queue/step fields of the running
   status are not carried, the rest are copied when present. *)
type observation = {
  id : string;
  progress : float option;
  window : float option;
  total_windows : float option;
  rendered_seconds : float option;
  eta_seconds : float option;
  phase : string option;
  refine_step : float option;
  refine_total : float option;
  preview_urls : string list option;
}

let observation id (running : running) =
  {
    id;
    progress = running.progress;
    window = running.window;
    total_windows = running.total_windows;
    rendered_seconds = running.rendered_seconds;
    eta_seconds = running.eta_seconds;
    phase = running.phase;
    refine_step = running.refine_step;
    refine_total = running.refine_total;
    preview_urls = running.preview_urls;
  }

let observation_json observation =
  let number name = function
    | Some value -> [ (name, Json.Number (Printf.sprintf "%g" value)) ]
    | None -> []
  in
  Json.Object
    ([ ("type", Json.String "generation-progress");
       ("id", Json.String observation.id) ]
    @ number "progress" observation.progress
    @ number "window" observation.window
    @ number "totalWindows" observation.total_windows
    @ number "renderedSeconds" observation.rendered_seconds
    @ number "etaSeconds" observation.eta_seconds
    @ (match observation.phase with
       | Some phase -> [ ("phase", Json.String phase) ]
       | None -> [])
    @ number "refineStep" observation.refine_step
    @ number "refineTotal" observation.refine_total
    @
    match observation.preview_urls with
    | Some urls ->
        [ ("previewUrls", Json.Array (List.map (fun url -> Json.String url) urls)) ]
    | None -> [])

type 'a wait_result =
  | Done of 'a
  | Failed_with of error
  | Interrupted

let cancel_timeout_ms = 5000.

(* Shared virtual-clock driver for wait/resultEvents. [emit] sees
   each running poll (resultEvents); [take] closes the stream after
   that many emitted observations. *)
let drive ?(poll = default_polling) ?interrupt_at_ms ?take ~emit started =
  let now = ref 0. in
  let deadline = poll.timeout_ms in
  let terminal = ref (is_terminal started.status) in
  let emitted = ref 0 in
  let best_effort_cancel () =
    match started.route.cancel with
    | None -> ()
    | Some cancel -> (
        match cancel () with
        | Ready _ -> ()
        | Hang -> now := !now +. cancel_timeout_ms)
  in
  (* Sleep until [until]; an interruption inside the sleep (or a
     hanging operation it bounds) wins over reaching it. Returns
     [Some outcome] when the wait ends during the sleep. *)
  let sleep_until until =
    match interrupt_at_ms with
    | Some at when at > !now && at <= until ->
        now := at;
        if not !terminal then best_effort_cancel ();
        Some Interrupted
    | _ ->
        now := until;
        None
  in
  let fetch_result () =
    (* The result fetch is bounded by the deadline and by an
       interruption; after a terminal status interruption does not
       cancel. *)
    match started.route.result () with
    | Ready (Ok value) -> Done value
    | Ready (Error error) -> Failed_with error
    | Hang -> (
        match sleep_until deadline with
        | Some outcome -> outcome
        | None -> Failed_with (timeout_error started.id poll.timeout_ms))
  in
  if !terminal then fetch_result ()
  else
    let rec loop first =
      if not first then
        (* Spaced schedule, delay capped at the deadline so a long
           interval fails at the deadline, not after it. *)
        match sleep_until (min (!now +. poll.interval_ms) deadline) with
        | Some outcome -> outcome
        | None ->
            if !now >= deadline then
              Failed_with (timeout_error started.id poll.timeout_ms)
            else poll_now ()
      else poll_now ()
    and poll_now () =
      if !now >= deadline then
        Failed_with (timeout_error started.id poll.timeout_ms)
      else
        match started.route.status () with
        | Hang -> (
            match sleep_until deadline with
            | Some outcome -> outcome
            | None ->
                Failed_with (timeout_error started.id poll.timeout_ms))
        | Ready status ->
            if is_terminal status then begin
              terminal := true;
              fetch_result ()
            end
            else begin
              (match status with
               | Running running -> emit (observation started.id running)
               | _ -> ());
              incr emitted;
              match take with
              | Some limit when !emitted >= limit ->
                  (* Closed early while running: cancel upstream. *)
                  best_effort_cancel ();
                  Interrupted
              | _ -> loop false
            end
    in
    loop true

(* wait: poll until terminal, then fetch the result through the
   route (non-completed terminal states surface their failure body
   that way). *)
let wait ?poll ?interrupt_at_ms started =
  drive ?poll ?interrupt_at_ms ~emit:(fun _ -> ()) started

(* resultEvents: one progress observation per running poll, then
   the expanded result. [take] models a consumer closing early. *)
let result_events ?poll ?interrupt_at_ms ?take started expand =
  let observations = ref [] in
  match
    drive ?poll ?interrupt_at_ms ?take
      ~emit:(fun observation -> observations := observation :: !observations)
      started
  with
  | Done value -> (List.rev !observations, Done (expand value))
  | Failed_with error -> (List.rev !observations, Failed_with error)
  | Interrupted -> (List.rev !observations, Interrupted)
