(* Mirror stub for lib/credential.ml: the types and codec
   surface lib/auth_models.ml and lib/auth_login.ml compile
   against. Connect never reaches the store operations;
   the codec below is the real one (extracted), the store
   is a plain entry list. *)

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

let value_of_json = function
  | Json.Object fields -> (
      let* type_name = required_string fields "type" in
      let* metadata = optional_metadata fields in
      match type_name with
      | "key" ->
          let* key = required_string fields "key" in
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

type store = { rows : entry list ref }

let create_store () = { rows = ref [] }

let all store = !(store.rows)

let list store integration_id =
  List.filter (fun entry -> entry.integration_id = integration_id) !(store.rows)

let create store ?id ?label ?activate ~integration_id value =
  let entry =
    {
      id = Option.value id ~default:"cred_stub";
      integration_id;
      label = Option.value label ~default:"default";
      active = Option.value activate ~default:true;
      value;
    }
  in
  store.rows := !(store.rows) @ [ entry ];
  entry
