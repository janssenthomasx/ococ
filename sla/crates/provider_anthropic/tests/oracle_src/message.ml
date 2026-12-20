(* Stub of lib/message.ml: only the json type provider_gemini and
   its dependency surfaces touch, verbatim. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
