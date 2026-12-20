(* Face for lib/json.ml: lib/system_prompt.ml uses only the
   Json.String constructor (encode) and a Json.String match
   (decode). The variant set is transcribed from
   lib/json.ml:7-13 so the verbatim system_prompt.ml
   typechecks against this face. *)
type t =
  | Null
  | Bool of bool
  | Number of string
  | String of string
  | Array of t list
  | Object of (string * t) list
