(* Credential stub: the in-memory store semantics of
   lib/credential.ml (create/list/update/remove/activate,
   active-first ordering, switched publication), with a
   deterministic id counter ("cred_N") so complete_auth's
   generated id is reproducible on both sides. *)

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

let id_counter = ref 0

let create_id () =
  incr id_counter;
  "cred_" ^ string_of_int !id_counter

let expiring ?(margin_ms = 5 * 60 * 1000) ~now_ms = function
  | OAuth { expires; _ } -> expires <> 0 && expires <= now_ms + margin_ms
  | Key _ | External _ -> false

type stored = { entry : entry; seq : int }

type switched_subscriber = integration_id:string -> string option -> unit

type store = {
  mutable rows : stored list;
  mutable next_seq : int;
  mutable switched_subscribers : switched_subscriber list;
}

let create_store () = { rows = []; next_seq = 0; switched_subscribers = [] }

let subscribe_switched store subscriber =
  store.switched_subscribers <- store.switched_subscribers @ [ subscriber ]

let publish_switched store ~integration_id credential_id =
  Mwlog.add
    (Printf.sprintf "cred.publish %s %s" integration_id
       (Option.value credential_id ~default:"-"));
  List.iter
    (fun subscriber ->
      try subscriber ~integration_id credential_id with _ -> ())
    store.switched_subscribers

let sorted rows =
  List.sort
    (fun a b ->
      match (a.entry.active, b.entry.active) with
      | false, true -> -1
      | true, false -> 1
      | _ ->
          if a.seq <> b.seq then compare a.seq b.seq
          else String.compare a.entry.id b.entry.id)
    rows

let all store = List.map (fun row -> row.entry) (sorted store.rows)

let list store integration_id =
  all store |> List.filter (fun entry -> entry.integration_id = integration_id)

let get store id =
  List.find_opt (fun row -> row.entry.id = id) store.rows
  |> Option.map (fun row -> row.entry)

let active_entry store integration_id =
  let candidates =
    List.filter (fun row -> row.entry.integration_id = integration_id) store.rows
  in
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

let set_active store integration_id active_id =
  store.rows <-
    List.map
      (fun row ->
        if row.entry.integration_id = integration_id then
          { row with entry = { row.entry with active = row.entry.id = active_id } }
        else row)
      store.rows

let create store ?id ?label ?activate ~integration_id value =
  let id = Option.value id ~default:(create_id ()) in
  if Option.is_some (get store id) then
    invalid_arg ("credential already exists: " ^ id);
  let current = active_entry store integration_id in
  let activate =
    match activate with Some false -> Option.is_none current | _ -> true
  in
  let entry =
    {
      id;
      integration_id;
      label = Option.value label ~default:"default";
      active = activate;
      value;
    }
  in
  if activate then set_active store integration_id id;
  store.rows <- store.rows @ [ { entry; seq = store.next_seq } ];
  store.next_seq <- store.next_seq + 1;
  if activate then publish_switched store ~integration_id (Some id);
  entry

let activate store id =
  match get store id with
  | None -> false
  | Some entry ->
      (match active_entry store entry.integration_id with
       | Some current when current.id = id -> ()
       | _ ->
           set_active store entry.integration_id id;
           publish_switched store ~integration_id:entry.integration_id
             (Some id));
      true

let update store id ?label ?value () =
  match get store id with
  | None -> false
  | Some _ ->
      store.rows <-
        List.map
          (fun row ->
            if row.entry.id = id then
              {
                row with
                entry =
                  {
                    row.entry with
                    label = Option.value label ~default:row.entry.label;
                    value = Option.value value ~default:row.entry.value;
                  };
              }
            else row)
          store.rows;
      true

let remove store id =
  match get store id with
  | None -> false
  | Some entry ->
      let was_active =
        match active_entry store entry.integration_id with
        | Some current -> current.id = id
        | None -> false
      in
      store.rows <- List.filter (fun row -> row.entry.id <> id) store.rows;
      (if was_active then
         let replacement =
           match
             List.filter
               (fun row -> row.entry.integration_id = entry.integration_id)
               store.rows
             |> List.sort (fun a b ->
                    if a.seq <> b.seq then compare b.seq a.seq
                    else String.compare b.entry.id a.entry.id)
           with
           | replacement :: _ ->
               set_active store entry.integration_id replacement.entry.id;
               Some replacement.entry.id
           | [] -> None
         in
         publish_switched store ~integration_id:entry.integration_id
           replacement);
      true
