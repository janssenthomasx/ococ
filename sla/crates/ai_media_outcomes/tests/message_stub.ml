(* Stub for Message: only the json type that lib/stream.ml's
   local Json parser produces. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
