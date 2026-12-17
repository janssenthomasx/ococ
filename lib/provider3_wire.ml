(* Provider request-path wiring: tool schema projection + dedupe
   (ai route/client.ts prepare: dedupe per sibling level, then
   ToolSchemaProjection.tools), hosted-tool declarations from
   settings/body config, and effort-update markers derived from
   model-switched history (core to-llm-message.ts modelSwitched +
   ai effort-updates.ts). *)

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number n -> (
      match int_of_string_opt n with
      | Some i -> Message.Int i
      | None -> Message.Float (Option.value (float_of_string_opt n) ~default:0.))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

(* route/client.ts dedupe: a JS Map keyed type:name keeps the last
   value at the first position. *)
let dedupe_tools (tools : Provider_openai.tool list) =
  let order = ref [] in
  let table = Hashtbl.create 16 in
  List.iter
    (fun (tool : Provider_openai.tool) ->
      if not (Hashtbl.mem table tool.name) then order := tool.name :: !order;
      Hashtbl.replace table tool.name tool)
    tools;
  List.rev_map (fun name -> Hashtbl.find table name) !order

(* Explicit sanitizer: settings.compatibility.sanitizer (model
   compatibility merged into settings) or settings.sanitizer. *)
let sanitizer_of_settings settings =
  let field name = function
    | Some (Json.Object fields) -> List.assoc_opt name fields
    | _ -> None
  in
  let as_string = function Some (Json.String s) -> Some s | _ -> None in
  match as_string (field "sanitizer" (field "compatibility" settings)) with
  | Some _ as value -> value
  | None -> as_string (field "sanitizer" settings)

let project_tools ?sanitizer ?protocol_sanitizer ~model_id tools =
  dedupe_tools tools
  |> List.map (fun (tool : Provider_openai.tool) ->
         {
           tool with
           Provider_openai.input_schema =
             message_of_json
               (Tool_schema_projection.model_compatibility ?sanitizer
                  ?protocol_sanitizer ~model_id
                  (json_of_message tool.input_schema));
         })

(* Hosted declarations appended to a built body. Anthropic/Mantle
   Messages and chat routes carry them in the top-level tools array;
   Gemini carries them as sibling tool objects next to
   functionDeclarations; Bedrock Converse in toolConfig.tools. *)
type hosted_route = Tools_array | Gemini_tools | Bedrock_tool_config

let append_hosted route body hosted =
  if hosted = [] then body
  else
    match (route, body) with
    | Tools_array, Message.Object fields ->
        let tools =
          match List.assoc_opt "tools" fields with
          | Some (Message.Array items) -> items @ hosted
          | _ -> hosted
        in
        Message.Object
          (List.filter (fun (k, _) -> k <> "tools") fields
          @ [ ("tools", Message.Array tools) ])
    | Gemini_tools, Message.Object fields ->
        let tools =
          match List.assoc_opt "tools" fields with
          | Some (Message.Array items) -> items @ hosted
          | _ -> hosted
        in
        Message.Object
          (List.filter (fun (k, _) -> k <> "tools") fields
          @ [ ("tools", Message.Array tools) ])
    | Bedrock_tool_config, Message.Object fields ->
        let config =
          match List.assoc_opt "toolConfig" fields with
          | Some (Message.Object config) -> config
          | _ -> []
        in
        let tools =
          match List.assoc_opt "tools" config with
          | Some (Message.Array items) -> items @ hosted
          | _ -> hosted
        in
        Message.Object
          (List.filter (fun (k, _) -> k <> "toolConfig") fields
          @ [
              ( "toolConfig",
                Message.Object
                  (List.filter (fun (k, _) -> k <> "tools") config
                  @ [ ("tools", Message.Array tools) ]) );
            ])
    | _, body -> body

(* --- effort markers (to-llm-message.ts modelSwitched) --- *)

let reasoning_efforts =
  [ "none"; "minimal"; "low"; "medium"; "high"; "xhigh"; "max" ]

(* variantEffort: undefined/default -> effort undefined (Some None);
   openai persistent -> disabled; known effort -> itself; anything
   else -> no marker at all (None). *)
let variant_effort variant provider_id =
  match variant with
  | None | Some "default" -> Some None
  | Some "persistent" when provider_id = "openai" -> Some (Some "disabled")
  | Some effort when List.mem effort reasoning_efforts -> Some (Some effort)
  | Some _ -> None

let effort_marker (message : Message.t) (model : Message.model_ref) =
  match message with
  | Message.ModelSelected { model = selected; previous = Some previous; _ } ->
      let same (ref : Message.model_ref) =
        ref.providerID = model.providerID && ref.id = model.id
      in
      if not (same selected && same previous) then None
      else (
        match
          ( variant_effort selected.variant model.providerID,
            variant_effort previous.variant model.providerID )
        with
        | Some effort, Some previous -> Some (effort, previous)
        | _ -> None)
  | _ -> None

let effort_markers history model =
  List.filter_map (fun message -> effort_marker message model) history

(* applyEffortUpdates + resolveEffortUpdates for one route: returns
   (keep markers, frozen top-level effort). Unsupported routes strip
   markers and keep the current effort on top; supported routes
   freeze the top level at the first marker's previous effort, and
   a last marker disagreeing with the current effort strips all. *)
let effort_plan ~protocol ~model_id ?updates_override ?thinking ~current
    history model =
  let markers = effort_markers history model in
  if markers = [] then (false, current)
  else
    let request =
      Effort_updates.make_request ~model_id ~protocol ?updates_override
        ?thinking
        (List.map
           (fun (effort, previous) -> Effort_updates.Effort { effort; previous })
           markers)
    in
    if not (Effort_updates.supports request) then (false, current)
    else
      let last_effort, _ = List.nth markers (List.length markers - 1) in
      if last_effort <> current then (false, current)
      else (true, snd (List.hd markers))

(* Hosted tool declarations from settings/body config: a hostedTools
   array, or tools entries whose type is not function. Overlay wins
   over settings. *)
let hosted_declarations settings overlay =
  let field name = function
    | Some (Json.Object fields) -> List.assoc_opt name fields
    | _ -> None
  in
  let type_of = function
    | Json.Object fields -> (
        match List.assoc_opt "type" fields with
        | Some (Json.String value) -> Some value
        | _ -> None)
    | _ -> None
  in
  let from json =
    match field "hostedTools" json with
    | Some (Json.Array items) -> List.map message_of_json items
    | _ -> (
        match field "tools" json with
        | Some (Json.Array items) ->
            items
            |> List.filter (fun item -> type_of item <> Some "function")
            |> List.map message_of_json
        | _ -> [])
  in
  match from overlay with [] -> from settings | hosted -> hosted

let strip_hosted_overlay overlay =
  match overlay with
  | Some (Json.Object fields) ->
      Some
        (Json.Object
           (fields
           |> List.filter (fun (name, _) -> name <> "hostedTools")
           |> List.map (fun (name, value) ->
                  if name = "tools" then
                    match value with
                    | Json.Array items ->
                        ( name,
                          Json.Array
                            (List.filter
                               (fun item ->
                                 match item with
                                 | Json.Object item_fields ->
                                     List.assoc_opt "type" item_fields
                                     = Some (Json.String "function")
                                 | _ -> false)
                               items) )
                    | _ -> (name, value)
                  else (name, value))))
  | other -> other
