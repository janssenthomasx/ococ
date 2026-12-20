(* Mirror stub for lib/message.ml: the json type verbatim
   (lines 64-71); provider_mistral touches nothing else of
   Message. *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
