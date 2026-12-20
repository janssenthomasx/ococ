(* Verbatim Message.json type from lib/message.ml lines 64-71;
   the rest of message.ml is not reached by provider_openai. *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
