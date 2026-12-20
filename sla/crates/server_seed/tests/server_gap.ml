(* Stub Server_gap: seed-state surface Server_seed touches.
   seed replaces the named collection (lib/server_gap.ml:1111). *)

type state = {
  collections : (string, Json.t list ref) Hashtbl.t;
  mutable project_id : string;
  mutable policies : Json.t list;
  mutable flags : Json.t;
}

let create () =
  {
    collections = Hashtbl.create 16;
    project_id = "";
    policies = [];
    flags = Json.Null;
  }

let collection state name =
  match Hashtbl.find_opt state.collections name with
  | Some items -> items
  | None ->
      let items = ref [] in
      Hashtbl.replace state.collections name items;
      items

let seed state name items = (collection state name) := items

let set_policies state policies = state.policies <- policies

let set_flags state flags = state.flags <- flags
