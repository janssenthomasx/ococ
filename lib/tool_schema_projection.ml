(* Port of packages/ai/src/protocols/utils/tool-schema.ts and
   gemini-json-schema.ts, plus the empty-input / Standard Schema
   helpers from packages/ai/src/tool.ts (read as text only).

   Every tool schema gets an object root; then an explicit sanitizer
   wins, [none] opts out, otherwise the protocol default applies,
   then the model name selects the family rules (gemini / kimi). *)

let schema_maps =
  [ "properties"; "patternProperties"; "$defs"; "definitions";
    "dependentSchemas"; "dependencies" ]

let values = [ "const"; "default"; "enum"; "examples"; "dependentRequired" ]

let is_record = function Json.Object _ -> true | _ -> false

let fields = function Json.Object f -> f | _ -> []

let map_values record f =
  Json.Object (List.map (fun (k, v) -> (k, f v k)) (fields record))

(* --- Gemini (gemini-json-schema.ts) --- *)

let rec gemini_node schema =
  match schema with
  | Json.Array items -> Json.Array (List.map gemini_node items)
  | Json.Object _ ->
      let properties =
        match Json.find "properties" schema with
        | Some (Json.Object _ as p) -> Some p
        | _ -> None
      in
      let step (key, value) =
        if List.mem key values then [ (key, value) ]
        else if List.mem key schema_maps && is_record value then
          [ (key, map_values value (fun v _ -> gemini_node v)) ]
        else if key = "required" && properties <> None then (
          match value with
          | Json.Array names ->
              let props = Option.get properties in
              [
                ( key,
                  Json.Array
                    (List.filter
                       (function
                         | Json.String name -> Json.find name props <> None
                         | _ -> false)
                       names) );
              ]
          | _ -> [ (key, gemini_node value) ])
        else if key = "exclusiveMinimum" then (
          match value with
          | Json.Bool true -> (
              match Json.find "minimum" schema with
              | Some (Json.Number _ as m) -> [ (key, m) ]
              | _ -> [])
          | Json.Bool false -> []
          | _ -> [ (key, gemini_node value) ])
        else if key = "exclusiveMaximum" then (
          match value with
          | Json.Bool true -> (
              match Json.find "maximum" schema with
              | Some (Json.Number _ as m) -> [ (key, m) ]
              | _ -> [])
          | Json.Bool false -> []
          | _ -> [ (key, gemini_node value) ])
        else if key = "minimum" && Json.find "exclusiveMinimum" schema = Some (Json.Bool true)
        then []
        else if key = "maximum" && Json.find "exclusiveMaximum" schema = Some (Json.Bool true)
        then []
        else if key = "items" then (
          match value with
          | Json.Array items ->
              [ ("prefixItems", Json.Array (List.map gemini_node items)) ]
          | _ -> [ (key, gemini_node value) ])
        else if key = "additionalItems" then (
          match Json.find "items" schema with
          | Some (Json.Array _) -> [ ("items", gemini_node value) ]
          | _ -> [ (key, gemini_node value) ])
        else [ (key, gemini_node value) ]
      in
      Json.Object (List.concat_map step (fields schema))
  | other -> other

(* Recursive $ref only through an optional property or potentially
   empty array items; other self-references become unconstrained. *)
let rec cut_loops schema target safe =
  match schema with
  | Json.Array items -> Json.Array (List.map (fun i -> cut_loops i target safe) items)
  | Json.Object _ ->
      if Json.find "$ref" schema = Some (Json.String target) && not safe then
        Json.Object []
      else
        let required =
          match Json.find "required" schema with
          | Some (Json.Array names) ->
              List.filter_map Json.as_string names
          | _ -> []
        in
        map_values schema (fun value key ->
            if List.mem key values then value
            else if key = "items" then
              let min_items =
                match Json.find "minItems" schema with
                | Some v -> Option.value (Json.as_float v) ~default:0.
                | None -> 0.
              in
              cut_loops value target (safe || not (min_items > 0.))
            else if key = "properties" && is_record value then
              map_values value (fun child name ->
                  cut_loops child target (safe || not (List.mem name required)))
            else if List.mem key schema_maps && is_record value then
              map_values value (fun child _ -> cut_loops child target safe)
            else cut_loops value target safe)
  | other -> other

let gemini schema =
  match gemini_node schema with
  | Json.Object _ as normalized ->
      let defs_cut =
        map_values normalized (fun value key ->
            if (key = "$defs" || key = "definitions") && is_record value then
              map_values value (fun def name ->
                  cut_loops def (Printf.sprintf "#/%s/%s" key name) false)
            else value)
      in
      (match cut_loops defs_cut "#" false with
       | Json.Object _ as r -> r
       | _ -> Json.Object [])
  | _ -> Json.Object []

(* --- Moonshot (tool-schema.ts) --- *)

let rec tuple_items items =
  let projected = List.map moonshot_node items in
  match projected with
  | [] -> Json.Object []
  | [ one ] -> one
  | _ -> Json.Object [ ("anyOf", Json.Array projected) ]

and enum_type values =
  let type_of = function
    | Json.Null -> "null"
    | Json.Array _ -> "array"
    | Json.Object _ -> "object"
    | Json.Bool _ -> "boolean"
    | Json.Number _ -> "number"
    | Json.String _ -> "string"
  in
  let types =
    List.fold_left
      (fun acc v ->
        let t = type_of v in
        if List.mem t acc then acc else acc @ [ t ])
      [] values
  in
  match types with
  | [ one ] -> Some (Json.String one)
  | [ _; _ ] when List.mem "null" types ->
      Some
        (Json.Array
           (List.map (fun t -> Json.String t)
              (List.filter (fun t -> t <> "null") types @ [ "null" ])))
  | _ -> None

and moonshot_node schema =
  match schema with
  | Json.Array items -> Json.Array (List.map moonshot_node items)
  | Json.Object _ -> (
      match Json.find "$ref" schema with
      | Some (Json.String ref_) -> Json.Object [ ("$ref", Json.String ref_) ]
      | _ ->
          let derived_type =
            match (Json.find "type" schema, Json.find "enum" schema) with
            | None, Some (Json.Array values) -> enum_type values
            | _ -> None
          in
          let step (key, value) =
            if List.mem key values then [ (key, value) ]
            else if List.mem key schema_maps && is_record value then
              [ (key, map_values value (fun v _ -> moonshot_node v)) ]
            else if key = "items" then (
              match Json.find "prefixItems" schema with
              | Some (Json.Array _) -> []
              | _ -> (
                  match value with
                  | Json.Array items -> [ (key, tuple_items items) ]
                  | _ -> [ (key, moonshot_node value) ]))
            else if key = "prefixItems" then (
              match value with
              | Json.Array prefix ->
                  let rest =
                    match Json.find "items" schema with
                    | Some (Json.Object _ as item) -> [ item ]
                    | Some (Json.Array items) -> items
                    | _ -> []
                  in
                  [ ("items", tuple_items (prefix @ rest)) ]
              | _ ->
                  if Json.find "items" schema <> None then []
                  else [ ("items", Json.Object []) ])
            else if key = "unevaluatedItems" then []
            else [ (key, moonshot_node value) ]
          in
          let head =
            match derived_type with
            | Some t -> [ ("type", t) ]
            | None -> []
          in
          Json.Object (head @ List.concat_map step (fields schema)))
  | other -> other

let moonshot schema =
  match moonshot_node schema with
  | Json.Object _ as projected -> projected
  | _ -> Json.Object []

(* --- object root + selection --- *)

let object_root schema =
  let fs = fields schema in
  let type_ = Json.find "type" schema in
  let not_ = Json.find "not" schema in
  let is_null_not =
    match not_ with
    | Some (Json.Object nf) ->
        List.assoc_opt "type" nf = Some (Json.String "null")
        && List.length nf = 1
    | _ -> false
  in
  if (type_ = None || type_ = Some (Json.String "object")) && is_null_not then
    Json.Object
      (("type", Json.String "object")
       :: List.filter (fun (k, _) -> k <> "not" && k <> "type") fs)
  else if type_ <> None then schema
  else
    let any_of_object_branch =
      match Json.find "anyOf" schema with
      | Some (Json.Array branches) ->
          List.exists
            (function
              | Json.Object bf ->
                  List.assoc_opt "type" bf = Some (Json.String "object")
                  && List.length bf = 1
              | _ -> false)
            branches
      | _ -> false
    in
    if any_of_object_branch then
      Json.Object
        (("type", Json.String "object")
         :: List.filter (fun (k, _) -> k <> "anyOf") fs)
    else Json.Object (("type", Json.String "object") :: fs)

type sanitizer = Gemini | Moonshot | No_sanitizer

let sanitizer_of_name = function
  | "gemini" -> Some Gemini
  | "moonshot" -> Some Moonshot
  | "none" -> Some No_sanitizer
  | _ -> None

let contains_ci haystack needle =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let lh = String.length h and ln = String.length n in
  let rec go i =
    if i + ln > lh then false
    else if String.sub h i ln = n then true
    else go (i + 1)
  in
  ln = 0 || go 0

(* Explicit sanitizer wins; [none] opts out; otherwise the protocol
   default, then the model name (gemini / kimi). [protocol_sanitizer]
   is [None] for a custom Api.make API, which converts schemas itself
   and therefore selects [none] -- callers pass [Some "none"] then;
   [None] here means the protocol declares no default. *)
let model_compatibility ?sanitizer ?protocol_sanitizer ~model_id schema =
  let root = object_root schema in
  let selected =
    match sanitizer with
    | Some _ as s -> s
    | None -> (
        match protocol_sanitizer with
        | Some _ as s -> s
        | None ->
            if contains_ci model_id "gemini" then Some "gemini"
            else if contains_ci model_id "kimi" then Some "moonshot"
            else None)
  in
  match Option.bind selected sanitizer_of_name with
  | Some Gemini -> gemini root
  | Some Moonshot -> moonshot root
  | Some No_sanitizer | None -> root

(* Applied once to every request tool, including namespace entries. *)
type entry =
  | Tool of { name : string; input_schema : Json.t }
  | Namespace of { name : string; tools : entry list }

let rec tools ?sanitizer ?protocol_sanitizer ~model_id entries =
  List.map
    (function
      | Tool t ->
          Tool
            {
              t with
              input_schema =
                model_compatibility ?sanitizer ?protocol_sanitizer ~model_id
                  t.input_schema;
            }
      | Namespace ns ->
          Namespace
            {
              ns with
              tools = tools ?sanitizer ?protocol_sanitizer ~model_id ns.tools;
            })
    entries

(* --- tool.ts: empty input struct + Standard Schema --- *)

let annotation_keywords =
  [ "title"; "description"; "default"; "examples"; "readOnly"; "writeOnly" ]

(* Effect emits { not: { type: "null" } } only for an encoded struct
   with no properties; annotations are kept, any other keyword (such
   as a check's minProperties) leaves the schema as emitted. *)
let empty_input_json_schema schema =
  let fs = fields schema in
  let rest = List.filter (fun (k, _) -> k <> "not") fs in
  let is_null_not =
    match List.assoc_opt "not" fs with
    | Some (Json.Object nf) ->
        List.assoc_opt "type" nf = Some (Json.String "null")
        && List.length nf = 1
    | _ -> false
  in
  if not is_null_not then None
  else if not (List.for_all (fun (k, _) -> List.mem k annotation_keywords) rest)
  then None
  else
    Some
      (Json.Object
         (rest
          @ [
              ("type", Json.String "object");
              ("properties", Json.Object []);
              ("additionalProperties", Json.Bool false);
            ]))

type issue = { message : string; path : string list }

(* SchemaError rendering: message, then at ["a", "b"] when pathed. *)
let issue_to_string issue =
  match issue.path with
  | [] -> issue.message
  | path ->
      Printf.sprintf "%s\n  at [%s]" issue.message
        (String.concat ", " (List.map (Printf.sprintf "%S") path))

let issues_to_string issues =
  String.concat "\n" (List.map issue_to_string issues)

(* validate(): issues fail like an Effect Schema decode; a throwing /
   rejecting validator fails with its message. *)
let validate_standard ~validate value =
  match validate value with
  | Ok v -> Ok v
  | Error issues -> Error (issues_to_string issues)

let invalid_tool_input message = "Invalid tool input: " ^ message

let output_schema_mismatch ~name message =
  Printf.sprintf "Tool %s returned a value that doesn't match its output schema: %s"
    name message

let standard_json_schema_error ~name ~vendor ~direction =
  Printf.sprintf
    "Tool `%s`'s %s %s schema can't produce JSON Schema. Use a schema that \
     implements Standard JSON Schema (https://standardschema.dev/json-schema), \
     such as a Valibot schema wrapped with `toStandardJsonSchema` from \
     @valibot/to-json-schema."
    name vendor direction

let standard_convert_error ~name ~vendor ~direction message =
  Printf.sprintf "Tool `%s`'s %s %s schema can't be converted to JSON Schema: %s"
    name vendor direction message

(* standardJsonSchema strips the top-level $schema key. *)
let strip_schema_key schema =
  Json.Object (List.filter (fun (k, _) -> k <> "$schema") (fields schema))
