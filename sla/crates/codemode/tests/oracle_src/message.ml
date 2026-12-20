(* Oracle dependency stub: only the Message.json type that
   lib/codemode.ml uses, copied verbatim from lib/message.ml
   (the full module pulls Session/Identifier/etc.). *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
