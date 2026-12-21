(* Stub face for lib/credential.ml: value/entry shapes and the
   value codec verbatim (value_to_json/value_of_json incl. the
   legacy configuration merge), create_id scripted through
   Message.Identifier. *)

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

let create_id () = "cred_" ^ Message.Identifier.ascending ()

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

let value_to_string value = Json.to_string (value_to_json value)

let value_of_string text =
  match Json.parse text with
  | Ok json -> value_of_json json
  | Error error -> Error (Json.error_to_string error)
