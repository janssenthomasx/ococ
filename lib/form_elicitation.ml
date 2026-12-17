(* ACP form elicitation, mirroring opencode's
   packages/cli/src/acp/elicitation.ts: a Form becomes an ACP
   elicitation/create requestedSchema only for credential-free
   kinds (question, websearch.provider), never collecting secrets;
   answers map back through the custom-answer fields. The TUI
   dialog and the terminal prompt are the other form surfaces. *)

let unshown_question_message =
  "The question couldn't be shown to the user in this client. Continue without an answer: make reasonable assumptions and state them, or ask the user in your reply if you can't proceed."

(* password|passphrase|secret|token|api[_ -]?key|credential|private[_ -]?key *)
let credential_like_text text =
  let lower = String.lowercase_ascii text in
  let contains needle =
    let rec go i =
      i + String.length needle <= String.length lower
      && (String.sub lower i (String.length needle) = needle || go (i + 1))
    in
    go 0
  in
  List.exists contains
    [
      "password";
      "passphrase";
      "secret";
      "token";
      "api_key";
      "api-key";
      "api key";
      "apikey";
      "credential";
      "private_key";
      "private-key";
      "private key";
      "privatekey";
    ]

type field = {
  key : string;
  type_ : string;
  title : string option;
  description : string option;
  required : bool;
  custom : bool;
  hidden : bool;
  default : Json.t option;
  options : (string * string * string option) list;
  format : string option;
  min_length : int option;
  max_length : int option;
  pattern : string option;
  minimum : float option;
  maximum : float option;
  min_items : int option;
  max_items : int option;
  when_ : Json.t option;
}

let field_of_json = function
  | Json.Object fields ->
      let string name =
        match List.assoc_opt name fields with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      let bool name =
        match List.assoc_opt name fields with
        | Some (Json.Bool value) -> value
        | _ -> false
      in
      let int name =
        Option.bind (List.assoc_opt name fields) Json.as_int
      in
      let float name =
        match List.assoc_opt name fields with
        | Some (Json.Number text) -> float_of_string_opt text
        | _ -> None
      in
      (match (string "key", string "type") with
      | Some key, Some type_ ->
          Some
            {
              key;
              type_;
              title = string "title";
              description = string "description";
              required = bool "required";
              custom = bool "custom";
              hidden = bool "hidden";
              default = List.assoc_opt "default" fields;
              options =
                (match List.assoc_opt "options" fields with
                | Some (Json.Array items) ->
                    List.filter_map
                      (function
                        | Json.Object option_fields -> (
                            match
                              ( List.assoc_opt "value" option_fields,
                                List.assoc_opt "label" option_fields )
                            with
                            | Some (Json.String value), Some (Json.String label) ->
                                Some
                                  ( value,
                                    label,
                                    match
                                      List.assoc_opt "description"
                                        option_fields
                                    with
                                    | Some (Json.String description) ->
                                        Some description
                                    | _ -> None )
                            | _ -> None)
                        | _ -> None)
                      items
                | _ -> []);
              format = string "format";
              min_length = int "minLength";
              max_length = int "maxLength";
              pattern = string "pattern";
              minimum = float "minimum";
              maximum = float "maximum";
              min_items = int "minItems";
              max_items = int "maxItems";
              when_ = List.assoc_opt "when" fields;
            }
      | _ -> None)
  | _ -> None

let is_select field =
  (field.type_ = "string" || field.type_ = "multiselect")
  && (field.type_ = "multiselect" || field.options <> [])

let credential_like field =
  let labels =
    if field.type_ = "string" || field.type_ = "multiselect" then
      List.map (fun (_, label, _) -> label) field.options
    else []
  in
  List.exists credential_like_text
    (field.key
    :: (Option.to_list field.title
       @ Option.to_list field.description @ labels))

(* A choice can't carry a secret, so a choice worded like one is
   still asked, without its typed answer. *)
let elicited field =
  if is_select field && field.custom && credential_like field then
    { field with custom = false }
  else field

let collects_secret field =
  if field.type_ = "boolean" then false
  else if is_select field && not field.custom then false
  else credential_like field

let custom_key field = field.key ^ "_custom"

let representable field keys =
  if field.type_ <> "string" && field.type_ <> "multiselect" then true
  else if not (is_select field) then true
  else
    let values = List.map (fun (value, _, _) -> value) field.options in
    let defaults =
      match field.default with
      | None -> []
      | Some (Json.String value) -> [ value ]
      | Some (Json.Array items) ->
          List.filter_map
            (function Json.String value -> Some value | _ -> None)
            items
      | Some _ -> []
    in
    if List.exists (fun value -> not (List.mem value values)) defaults then
      false
    else if not field.custom then true
    else if field.required || List.mem (custom_key field) keys then false
    else
      field.type_ = "string"
      || (field.min_items = None && field.max_items = None)

let number_json value =
  if Float.is_integer value then
    Json.Number (string_of_int (int_of_float value))
  else Json.Number (Printf.sprintf "%g" value)

(* Core rejects an empty string for a required field. *)
let string_constraints field =
  (match field.format with
  | Some format -> [ ("format", Json.String format) ]
  | None -> [])
  @ (let min_length =
       if field.required then
         Some (max (Option.value field.min_length ~default:0) 1)
       else field.min_length
     in
     match min_length with
     | Some value -> [ ("minLength", Json.Number (string_of_int value)) ]
     | None -> [])
  @ (match field.max_length with
    | Some value -> [ ("maxLength", Json.Number (string_of_int value)) ]
    | None -> [])
  @
  match field.pattern with
  | Some pattern -> [ ("pattern", Json.String pattern) ]
  | None -> []

let options_json field =
  Json.Array
    (List.map
       (fun (value, label, description) ->
         Json.Object
           ([
              ("const", Json.String value);
              ("title", Json.String label);
            ]
           @
           match description with
           | Some description -> [ ("description", Json.String description) ]
           | None -> []))
       field.options)

let base_properties field =
  (match field.title with
  | Some title -> [ ("title", Json.String title) ]
  | None -> [])
  @
  match field.description with
  | Some description -> [ ("description", Json.String description) ]
  | None -> []

let default_property field =
  match field.default with
  | Some default -> [ ("default", default) ]
  | None -> []

let other_property field description =
  ( custom_key field,
    Json.Object
      ([
         ("type", Json.String "string");
         ( "title",
           Json.String
             (Option.value field.title ~default:field.key ^ " (other)") );
         ("description", Json.String description);
       ]
      @ if field.type_ = "string" then string_constraints field else []) )

let properties field =
  match field.type_ with
  | "string" ->
      if not (is_select field) then
        [
          ( field.key,
            Json.Object
              ([ ("type", Json.String "string") ]
              @ base_properties field @ string_constraints field
              @ default_property field) );
        ]
      else
        let select =
          ( field.key,
            Json.Object
              ([ ("type", Json.String "string") ]
              @ base_properties field
              @ [ ("oneOf", options_json field) ]
              @ default_property field) )
        in
        if field.custom then
          [ select; other_property field "Type your own answer" ]
        else [ select ]
  | "multiselect" ->
      let min_items =
        if field.required then
          Some (max (Option.value field.min_items ~default:0) 1)
        else field.min_items
      in
      let select =
        ( field.key,
          Json.Object
            ([ ("type", Json.String "array") ]
            @ base_properties field
            @ [
                ( "items",
                  Json.Object [ ("anyOf", options_json field) ] );
              ]
            @ (match min_items with
              | Some value ->
                  [ ("minItems", Json.Number (string_of_int value)) ]
              | None -> [])
            @ (match field.max_items with
              | Some value ->
                  [ ("maxItems", Json.Number (string_of_int value)) ]
              | None -> [])
            @ default_property field) )
      in
      if field.custom then
        [ select; other_property field "Add your own answer" ]
      else [ select ]
  | "number" | "integer" ->
      [
        ( field.key,
          Json.Object
            ([ ("type", Json.String field.type_) ]
            @ base_properties field
            @ (match field.minimum with
              | Some value -> [ ("minimum", number_json value) ]
              | None -> [])
            @ (match field.maximum with
              | Some value -> [ ("maximum", number_json value) ]
              | None -> [])
            @ default_property field) );
      ]
  | "boolean" ->
      [
        ( field.key,
          Json.Object
            ([ ("type", Json.String "boolean") ]
            @ base_properties field @ default_property field) );
      ]
  | _ -> []

(* requestedSchema: only credential-free kinds, no external fields,
   no conditional fields, hidden required needs a default, every
   visible field representable. *)
let requested_schema ~form_elicitation ~metadata ~fields =
  if not form_elicitation then None
  else
    let kind =
      match metadata with
      | Some (Json.Object fields) -> (
          match List.assoc_opt "kind" fields with
          | Some (Json.String kind) -> Some kind
          | _ -> None)
      | _ -> None
    in
    if kind <> Some "question" && kind <> Some "websearch.provider" then
      None
    else
      let parsed = List.filter_map field_of_json fields in
      if List.length parsed <> List.length fields then None
      else
        let elicited_fields = List.map elicited parsed in
        if List.exists collects_secret elicited_fields then None
        else
          let input_fields =
            List.filter (fun field -> field.type_ <> "external") elicited_fields
          in
          if
            List.length input_fields <> List.length fields
            || List.exists (fun field -> field.when_ <> None) input_fields
            || List.exists
                 (fun field ->
                   field.hidden && field.required && field.default = None)
                 input_fields
          then None
          else
            let keys = List.map (fun field -> field.key) input_fields in
            let visible =
              List.filter (fun field -> not field.hidden) input_fields
            in
            if
              not
                (List.for_all
                   (fun field -> representable field keys)
                   visible)
            then None
            else
              Some
                (Json.Object
                   [
                     ("type", Json.String "object");
                     ( "properties",
                       Json.Object
                         (List.concat_map properties visible) );
                     ( "required",
                       Json.Array
                         (visible
                         |> List.filter (fun field -> field.required)
                         |> List.map (fun field -> Json.String field.key)) );
                   ])

let field_answer field content =
  if field.type_ <> "external" && field.hidden then field.default
  else
    let value = List.assoc_opt field.key content in
    if
      (field.type_ <> "string" && field.type_ <> "multiselect")
      || (not field.custom) || not (is_select field)
    then value
    else
      match List.assoc_opt (custom_key field) content with
      | Some (Json.String custom) when String.trim custom <> "" ->
          if field.type_ = "string" then Some (Json.String custom)
          else
            Some
              (Json.Array
                 ((match value with
                   | Some (Json.Array items) -> items
                   | _ -> [])
                 @ [ Json.String custom ]))
      | _ -> value

(* answer(): accept maps content through the fields; anything else
   cancels. *)
let answer ~fields ~action ~content =
  if action <> "accept" then None
  else
    let content =
      match content with Some (Json.Object fields) -> fields | _ -> []
    in
    let parsed = List.filter_map field_of_json fields in
    Some
      (List.filter_map
         (fun field ->
           Option.map
             (fun value -> (field.key, value))
             (field_answer (elicited field) content))
         parsed)

(* The elicitation/create params (ask()). *)
let create_params ~session_id ?tool_call_id ~message ~requested_schema () =
  Json.Object
    ([
       ("mode", Json.String "form");
       ("sessionId", Json.String session_id);
     ]
    @ (match tool_call_id with
      | Some id -> [ ("toolCallId", Json.String id) ]
      | None -> [])
    @ [
        ("message", Json.String message);
        ("requestedSchema", requested_schema);
      ])
