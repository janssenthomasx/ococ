(* Mirror stub for lib/message.ml: the surface
   Session_store reads (model_ref, id, type_name,
   now_ms, create_session_id) plus a body whose length
   drives the reachable-words byte estimate. Clock, id
   counter and cwd are scripted by the oracle driver so
   both sides of the differential observe identical
   values. make copies strings so no two messages share
   string objects (reachable_words sharing stays
   per-message). *)

type model_ref = { id : string; providerID : string; variant : string option }

type t = { id : string; typ : string; body : string }

let fresh s = Bytes.to_string (Bytes.of_string s)

let make ~id ~typ ~body = { id = fresh id; typ = fresh typ; body = fresh body }
let id message = message.id
let type_name message = message.typ

let clock = ref 0L
let set_now value = clock := value
let now_ms () = !clock

let session_counter = ref 0

let create_session_id () =
  incr session_counter;
  Printf.sprintf "ses_%06d" !session_counter

let cwd = ref "/cwd"
let set_cwd value = cwd := value
