(* Credential values and the in-memory store, mirroring opencode:
   packages/schema/src/credential.ts (Value/Entry),
   packages/schema/src/credential-legacy.ts (stored/export decode),
   packages/core/src/credential.ts (create/list/activate/update/remove
   semantics) and packages/core/src/credential/sql.ts (table shape).
   SQLite persistence joins with the storage segment; no real secret is
   ever written by this module. *)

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

(* Credential.Info in core/src/credential.ts: Entry without [active]. *)
type info = {
  info_id : string;
  info_integration_id : string;
  info_label : string;
  info_value : value;
}

let info_of_entry entry =
  {
    info_id = entry.id;
    info_integration_id = entry.integration_id;
    info_label = entry.label;
    info_value = entry.value;
  }

(* Credential.ID.create: "cred_" ^ ascending() *)
let create_id () = "cred_" ^ Message.Identifier.ascending ()

let method_name = function
  | Key _ -> "key"
  | OAuth _ -> "oauth"
  | External _ -> "external"

(* core/src/credential.ts expiring: expires 0 means no lifetime,
   default margin five minutes. *)
let expiring ?(margin_ms = 5 * 60 * 1000) ~now_ms = function
  | OAuth { expires; _ } -> expires <> 0 && expires <= now_ms + margin_ms
  | Key _ | External _ -> false

(* --- JSON codec (Credential.Value / Credential.Entry) --- *)

let metadata_field = function
  | None -> []
  | Some fields -> [ ("metadata", Json.Object fields) ]

let value_to_json = function
  | Key { key; metadata } ->
      Json.Object
        ([ ("type", Json.String "key"); ("key", Json.String key) ]
        @ metadata_field metadata)
  | OAuth { method_id; refresh; access; expires; metadata } ->
      Json.Object
        ([
           ("type", Json.String "oauth");
           ("methodID", Json.String method_id);
           ("refresh", Json.String refresh);
           ("access", Json.String access);
           ("expires", Json.Number (string_of_int expires));
         ]
        @ metadata_field metadata)
  | External { method_id; metadata } ->
      Json.Object
        ([
           ("type", Json.String "external");
           ("methodID", Json.String method_id);
         ]
        @ metadata_field metadata)

let entry_to_json entry =
  Json.Object
    [
      ("id", Json.String entry.id);
      ("integrationID", Json.String entry.integration_id);
      ("label", Json.String entry.label);
      ("active", Json.Bool entry.active);
      ("value", value_to_json entry.value);
    ]

let required_string fields name =
  match Json.find name (Json.Object fields) with
  | Some (Json.String value) -> Ok value
  | Some _ -> Error (name ^ " must be a string")
  | None -> Error ("missing " ^ name)

let optional_metadata fields =
  match Json.find "metadata" (Json.Object fields) with
  | None -> Ok None
  | Some (Json.Object metadata) -> Ok (Some metadata)
  | Some _ -> Error "metadata must be an object"

let ( let* ) = Result.bind

(* Decodes current and legacy stored shapes. Legacy key credentials
   kept setup-form answers in [configuration]; they merge over
   [metadata] on decode and are never encoded back
   (credential-legacy.ts). *)
let value_of_json = function
  | Json.Object fields -> (
      let* type_name = required_string fields "type" in
      let* metadata = optional_metadata fields in
      match type_name with
      | "key" ->
          let* key = required_string fields "key" in
          let* metadata =
            match Json.find "configuration" (Json.Object fields) with
            | None -> Ok metadata
            | Some (Json.Object configuration) ->
                let base = Option.value metadata ~default:[] in
                Ok
                  (Some
                     (List.filter
                        (fun (name, _) ->
                          not (List.mem_assoc name configuration))
                        base
                     @ configuration))
            | Some _ -> Error "configuration must be an object"
          in
          Ok (Key { key; metadata })
      | "oauth" ->
          let* method_id = required_string fields "methodID" in
          let* refresh = required_string fields "refresh" in
          let* access = required_string fields "access" in
          let* expires =
            match Json.find "expires" (Json.Object fields) with
            | Some value -> (
                match Json.as_int value with
                | Some expires when expires >= 0 -> Ok expires
                | _ -> Error "expires must be a non-negative integer")
            | None -> Error "missing expires"
          in
          Ok (OAuth { method_id; refresh; access; expires; metadata })
      | "external" ->
          let* method_id = required_string fields "methodID" in
          Ok (External { method_id; metadata })
      | other -> Error ("unknown credential type: " ^ other))
  | _ -> Error "credential value must be an object"

(* The public Credential.Value schema does not know [configuration]:
   it is dropped, metadata stays as written. *)
let value_of_json_public = function
  | Json.Object fields ->
      value_of_json
        (Json.Object
           (List.filter (fun (name, _) -> name <> "configuration") fields))
  | other -> value_of_json other

let entry_of_json = function
  | Json.Object fields ->
      let* id = required_string fields "id" in
      let* integration_id = required_string fields "integrationID" in
      let* label = required_string fields "label" in
      let* active =
        match Json.find "active" (Json.Object fields) with
        | Some (Json.Bool active) -> Ok active
        | Some _ -> Error "active must be a boolean"
        | None -> Error "missing active"
      in
      let* value =
        match Json.find "value" (Json.Object fields) with
        | Some value -> value_of_json value
        | None -> Error "missing value"
      in
      Ok { id; integration_id; label; active; value }
  | _ -> Error "credential entry must be an object"

let value_to_string value = Json.to_string (value_to_json value)

let value_of_string text =
  match Json.parse text with
  | Ok json -> value_of_json json
  | Error error -> Error (Json.error_to_string error)

let entry_to_string entry = Json.to_string (entry_to_json entry)

let entry_of_string text =
  match Json.parse text with
  | Ok json -> entry_of_json json
  | Error error -> Error (Json.error_to_string error)

(* --- In-memory store (core Credential service semantics) --- *)

type stored = { entry : entry; seq : int }

(* Credential.Event.Switched subscribers (bus, global): a create
   that activates, an activate that changes the selection, and a
   remove of the selected credential publish the integration whose
   account changed, with the new credential id (None when none is
   left). *)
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
  List.iter
    (fun subscriber ->
      try subscriber ~integration_id credential_id with _ -> ())
    store.switched_subscribers

(* rows(): order by active asc, time_created asc, id asc. *)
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

(* integration.ts resolveConnections + model-resolver.ts prepare:
   the active connection is the first of shared sign-in
   credentials (store order reversed), then own credentials
   (reversed), then present env vars. credentialID is set only
   for a credential connection; an env connection, no connection,
   or a provider naming an identity (connection not consulted)
   leaves it undefined. *)
let connection_credential_id store ~integration_id
    ?(shared_integration_ids = []) ?(env_names = [])
    ?(getenv = fun _ -> None) ?(identity_named = false) () =
  if identity_named then None
  else
    let first_credential ids =
      List.find_map
        (fun id ->
          match List.rev (list store id) with
          | entry :: _ -> Some entry.id
          | [] -> None)
        ids
    in
    match first_credential shared_integration_ids with
    | Some _ as id -> id
    | None -> (
        match first_credential [ integration_id ] with
        | Some _ as id -> id
        | None ->
            (* Env connection or none: no credentialID either way. *)
            ignore
              (List.exists
                 (fun name ->
                   match getenv name with
                   | Some value -> value <> ""
                   | None -> false)
                 env_names);
            None)

(* integration.ts resolveConnections[0] as an entry: shared
   sign-in credentials first (each group reversed from store
   order), then own credentials reversed. Env connections carry
   no entry. *)
let connection_entry store ~integration_id
    ?(shared_integration_ids = []) () =
  let first ids =
    List.find_map
      (fun id ->
        match List.rev (list store id) with
        | entry :: _ -> Some entry
        | [] -> None)
      ids
  in
  match first shared_integration_ids with
  | Some _ as entry -> entry
  | None -> first [ integration_id ]

let set_active store integration_id active_id =
  store.rows <-
    List.map
      (fun row ->
        if row.entry.integration_id = integration_id then
          { row with entry = { row.entry with active = row.entry.id = active_id } }
        else row)
      store.rows

(* integration.ts createCredential label choice: the integration
   name, then "<name> 2", "<name> 3", ... avoiding existing labels
   for that integration. *)
let unique_label store ~integration_id base =
  let taken =
    List.filter_map
      (fun row ->
        if row.entry.integration_id = integration_id then
          Some row.entry.label
        else None)
      store.rows
  in
  if not (List.mem base taken) then base
  else
    let rec next n =
      let candidate = Printf.sprintf "%s %d" base n in
      if List.mem candidate taken then next (n + 1) else candidate
    in
    next 2

(* create: label defaults to "default". The new credential becomes the
   selection unless activate is false and the integration already has
   a credential. *)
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

(* remove: deleting the selected credential selects the newest
   remaining one for the integration. *)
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
