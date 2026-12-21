(* Message face generate_ops / provider_media / stream /
   session_runner read: the json value type, the session error
   record, and scripted Identifier queues. *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
type error = {
  type_ : string;
  message : string;
  status : int option;
  retryAfterMs : int option;
}
module Identifier = struct
  let ascending_queue : string list ref = ref []
  let descending_queue : string list ref = ref []
  let pop queue fallback =
    match !queue with
    | value :: rest ->
        queue := rest;
        value
    | [] -> fallback
  let ascending () = pop ascending_queue "asc0"
  let descending () = pop descending_queue "desc0"
end
