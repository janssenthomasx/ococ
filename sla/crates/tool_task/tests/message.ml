(* Differential stub for lib/message.ml: only the surface
   tool_task/session/session_store touch, with deterministic
   id/clock counters so the SLA mirror can match byte-for-byte. *)

type model_ref = { id : string; providerID : string; variant : string option }

type t = User of { id : string; text : string }

let msg_counter = ref 0

let ses_counter = ref 0

let clock = ref 1000

let create_id () =
  incr msg_counter;
  "msg_" ^ string_of_int !msg_counter

let create_session_id () =
  incr ses_counter;
  "ses_stub_" ^ string_of_int !ses_counter

let now_ms () =
  incr clock;
  Int64.of_int !clock

let user ?id ?metadata:_ ?files:_ ?agents:_ ?skills:_ ?time_created:_ text =
  User { id = Option.value id ~default:(create_id ()); text }

let id = function User u -> u.id

let text_of = function User u -> u.text
