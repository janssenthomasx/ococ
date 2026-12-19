(* Verbatim extraction of the json and tokens types from
   lib/message.ml (lines 64-71 and 169-175), as in slice 1.
   lib/session_usage.ml uses only these two Message types;
   the full message.ml closure is a later slice. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list

type tokens = {
  input : float;
  output : float;
  reasoning : float;
  cache_read : float;
  cache_write : float;
}
