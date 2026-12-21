(* Face: Credential (real JSON codec semantics). *)
type metadata = (string * Json.t) list
type value =
  | Key of { key : string; metadata : metadata option }
  | OAuth of { method_id : string; refresh : string; access : string; expires : int; metadata : metadata option }
  | External of { method_id : string; metadata : metadata option }
type entry = { id : string; integration_id : string; label : string; active : bool; value : value }
type info = { info_id : string; info_integration_id : string; info_label : string; info_value : value }
let info_of_entry entry = { info_id = entry.id; info_integration_id = entry.integration_id; info_label = entry.label; info_value = entry.value }
let create_id () = "cred_" ^ Message.Identifier.ascending ()
let method_name = function Key _ -> "key" | OAuth _ -> "oauth" | External _ -> "external"
let metadata_field = function None -> [] | Some fields -> [ ("metadata", Json.Object fields) ]
let value_to_json = function
  | Key { key; metadata } -> Json.Object ([ ("type", Json.String "key"); ("key", Json.String key) ] @ metadata_field metadata)
  | OAuth { method_id; refresh; access; expires; metadata } -> Json.Object ([ ("type", Json.String "oauth"); ("methodID", Json.String method_id); ("refresh", Json.String refresh); ("access", Json.String access); ("expires", Json.Number (string_of_int expires)) ] @ metadata_field metadata)
  | External { method_id; metadata } -> Json.Object ([ ("type", Json.String "external"); ("methodID", Json.String method_id) ] @ metadata_field metadata)
let entry_to_json entry =
  Json.Object [ ("id", Json.String entry.id); ("integrationID", Json.String entry.integration_id); ("label", Json.String entry.label); ("active", Json.Bool entry.active); ("value", value_to_json entry.value) ]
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
          let* metadata =
            match Json.find "configuration" (Json.Object fields) with
            | None -> Ok metadata
            | Some (Json.Object configuration) ->
                let base = Option.value metadata ~default:[] in
                Ok (Some (List.filter (fun (name, _) -> not (List.mem_assoc name configuration)) base @ configuration))
            | Some _ -> Error "configuration must be an object" in
          Ok (Key { key; metadata })
      | "oauth" ->
          let* method_id = required_string fields "methodID" in
          let* refresh = required_string fields "refresh" in
          let* access = required_string fields "access" in
          let* expires =
            match Json.find "expires" (Json.Object fields) with
            | Some value -> (match Json.as_int value with Some expires when expires >= 0 -> Ok expires | _ -> Error "expires must be a non-negative integer")
            | None -> Error "missing expires" in
          Ok (OAuth { method_id; refresh; access; expires; metadata })
      | "external" ->
          let* method_id = required_string fields "methodID" in
          Ok (External { method_id; metadata })
      | other -> Error ("unknown credential type: " ^ other))
  | _ -> Error "credential value must be an object"
let value_of_json_public = function
  | Json.Object fields -> value_of_json (Json.Object (List.filter (fun (name, _) -> name <> "configuration") fields))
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
        | None -> Error "missing active" in
      let* value =
        match Json.find "value" (Json.Object fields) with
        | Some value -> value_of_json value
        | None -> Error "missing value" in
      Ok { id; integration_id; label; active; value }
  | _ -> Error "credential entry must be an object"
let value_to_string value = Json.to_string (value_to_json value)
let value_of_string text =
  match Json.parse text with Ok json -> value_of_json json | Error error -> Error (Json.error_to_string error)
let entry_to_string entry = Json.to_string (entry_to_json entry)
let entry_of_string text =
  match Json.parse text with Ok json -> entry_of_json json | Error error -> Error (Json.error_to_string error)
