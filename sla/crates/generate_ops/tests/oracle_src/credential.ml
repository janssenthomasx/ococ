(* Credential face: value/entry types and method_name verbatim
   from lib/credential.ml; the store is scripted rows whose
   list order mirrors the real store (active asc, seq asc,
   id asc, then filter by integration). *)
type metadata = (string * Json.t) list
type value =
  | Key of { key : string; metadata : metadata option }
  | OAuth of {
      method_id : string;
      refresh : string;
      access : string;
      expires : int;
      metadata : metadata option;
    }
  | External of { method_id : string; metadata : metadata option }
type entry = {
  id : string;
  integration_id : string;
  label : string;
  active : bool;
  value : value;
}
let method_name = function
  | Key _ -> "key"
  | OAuth _ -> "oauth"
  | External _ -> "external"
type store = { rows : (entry * int) list }
let store_of rows = { rows }
let list store integration_id =
  store.rows
  |> List.sort (fun (a, seq_a) (b, seq_b) ->
         match (a.active, b.active) with
         | false, true -> -1
         | true, false -> 1
         | _ ->
             if seq_a <> seq_b then compare seq_a seq_b
             else String.compare a.id b.id)
  |> List.filter_map (fun (entry, _) ->
         if entry.integration_id = integration_id then Some entry else None)
