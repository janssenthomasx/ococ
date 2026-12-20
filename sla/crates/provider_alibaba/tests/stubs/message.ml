(* Mirror stub for lib/message.ml: only the json type
   (verbatim, lib/message.ml lines 64-71) is in the
   provider_alibaba closure. *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
