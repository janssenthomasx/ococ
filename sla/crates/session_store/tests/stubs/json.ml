(* Mirror stub for lib/json.ml: only the Json.t shape
   Session carries in metadata/permissions. *)

type t =
  | Null
  | Bool of bool
  | Number of string
  | String of string
  | Array of t list
  | Object of (string * t) list
