(* Scripted-face Credential store: entries in a list, active
   entry = first active entry for the integration. *)

type value =
  | Key of { key : string; metadata : (string * Json.t) list option }
  | OAuth of { access : string }
  | External of string

type entry = {
  id : string;
  integration_id : string;
  active : bool;
  value : value;
}

type store = entry list

let active_entry store integration_id =
  List.find_opt
    (fun entry -> entry.integration_id = integration_id && entry.active)
    store

let list store integration_id =
  List.filter (fun entry -> entry.integration_id = integration_id) store
