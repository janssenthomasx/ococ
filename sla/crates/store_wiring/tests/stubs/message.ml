(* Mirror stub for lib/message.ml: only the surface the
   store_wiring differential exercises. Clock, id counters and
   cwd are scripted by the oracle driver so both sides of the
   differential observe identical values. *)

type model_ref = { id : string; providerID : string }

type t = { id : string; typ : string }

let make ~id ~typ = { id; typ }
let id message = message.id
let type_name message = message.typ

let clock = ref 0L
let set_now value = clock := value
let now_ms () = !clock

let session_counter = ref 0

let create_session_id () =
  incr session_counter;
  Printf.sprintf "ses_%06d" !session_counter

let cwd = ref "CWD"
let set_cwd value = cwd := value

module Identifier = struct
  let counter = ref 0

  let ascending () =
    incr counter;
    Printf.sprintf "%06d" !counter
end
