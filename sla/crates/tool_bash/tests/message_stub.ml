(* Mirror surface for the real Message module: tool_bash
   only constructs Bool/String json values for the
   on_interrupted payload. The full variant set matches
   lib/message.ml so the type is identical. *)
type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
