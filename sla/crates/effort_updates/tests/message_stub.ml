(* Message.json face stub: the only Message surface
   lib/effort_updates.ml touches (verbatim type from
   lib/message.ml). *)

type json =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | Array of json list
  | Object of (string * json) list
