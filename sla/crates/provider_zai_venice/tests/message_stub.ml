(* Verbatim closure face of lib/message.ml reached by
   lib/provider_zai_venice.ml: the json type (lines 64-71). *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
