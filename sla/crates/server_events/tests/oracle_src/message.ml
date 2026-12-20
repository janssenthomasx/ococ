(* Scripted Message stub: the value types server_events
   touches, with now_ms / create_id / id fed from queues the
   oracle scripts (mirrored by SeHost queues in SLA). *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type model_ref = { id : string; providerID : string; variant : string option }

type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}

type tokens = {
  input : float;
  output : float;
  reasoning : float;
  cache_read : float;
  cache_write : float;
}

(* A settled message: server_events only reads its id and the
   Message_json.to_json content projection. *)
type t = { msg_id : string; content_json : json }

let id message = message.msg_id

let now_queue : int64 list ref = ref []
let create_id_queue : string list ref = ref []

let script_now values = now_queue := !now_queue @ values
let script_create_id values = create_id_queue := !create_id_queue @ values

let now_ms () =
  match !now_queue with
  | value :: rest ->
      now_queue := rest;
      value
  | [] -> 0L

let create_id () =
  match !create_id_queue with
  | value :: rest ->
      create_id_queue := rest;
      value
  | [] -> "msg_unscripted"
