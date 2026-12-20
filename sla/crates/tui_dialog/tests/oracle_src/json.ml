(* Json stub for the tui_dialog oracle: the value type and
   find, same surface lib/tui_keybind.ml uses (constructors
   match lib/json.ml). *)
type t =
  | Null
  | Bool of bool
  | Number of string
  | String of string
  | Array of t list
  | Object of (string * t) list

let find key = function
  | Object fields -> List.assoc_opt key fields
  | _ -> None
