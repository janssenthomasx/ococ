(* Minimal extract of lib/credential.ml for the managed_policy
   differential oracle: metadata/value/entry types (lines
   9-28), stored (line 202) and active_entry (lines 249-266),
   verbatim; the store record keeps only rows (the subscriber
   face is untouched by Managed_policy). *)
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

type stored = { entry : entry; seq : int }

type store = { mutable rows : stored list }

let active_entry store integration_id =
  let candidates =
    List.filter (fun row -> row.entry.integration_id = integration_id) store.rows
  in
  (* currentActive: active desc, time_created desc, id desc. *)
  match
    List.sort
      (fun a b ->
        match (a.entry.active, b.entry.active) with
        | true, false -> -1
        | false, true -> 1
        | _ ->
            if a.seq <> b.seq then compare b.seq a.seq
            else String.compare b.entry.id a.entry.id)
      candidates
  with
  | row :: _ -> Some row.entry
  | [] -> None
