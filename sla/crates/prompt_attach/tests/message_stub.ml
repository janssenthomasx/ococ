(* Verbatim extraction: lib/message.ml lines 64-71 (json type). *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
