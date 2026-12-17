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
let effort_plan ~protocol ~model_id ?updates_override ?thinking
    ?context_management ?reasoning_mode ?body_reasoning_mode
    ?(persistent_reasoning = false) ~current history model =
  let markers = effort_markers history model in
  if markers = [] then (false, current)
  else
    let request =
      Effort_updates.make_request ~model_id ~protocol ?updates_override
        ?thinking ?context_management ?reasoning_mode ?body_reasoning_mode
        ~persistent_reasoning
        (List.map
           (fun (effort, previous) -> Effort_updates.Effort { effort; previous })
           markers)
    in
    if not (Effort_updates.supports request) then (false, current)
    else
      let last_effort, _ = List.nth markers (List.length markers - 1) in
      if last_effort <> current then (false, current)
      else (true, snd (List.hd markers))

(* Responses native options (openai-responses.ts Options +
   Experimental): contextManagement / reasoningMode /
   reasoningContext ride settings/body under camelCase names;
   experimental.persistentReasoning {deadline} replaces effort and
   adds the hosted clock tool. Overlay wins over settings. *)
type responses_native = {
  context_management : int option list;
  reasoning_mode : string option;
  reasoning_context : string option;
  persistent_deadline : string option;
  persistent_requested : bool;
}

let responses_native settings overlay =
  let field name = function
    | Some (Json.Object fields) -> List.assoc_opt name fields
    | _ -> None
  in
  let pick name =
    match field name overlay with
    | Some _ as value -> value
    | None -> field name settings
  in
  let as_string = function Some (Json.String s) -> Some s | _ -> None in
  let context_management =
    match pick "contextManagement" with
    | Some (Json.Array items) ->
        List.map
          (fun item ->
            match field "compactThreshold" (Some item) with
            | Some (Json.Number n) -> int_of_string_opt n
            | _ -> None)
          items
    | _ -> []
  in
  let experimental = pick "experimental" in
  let persistent = field "persistentReasoning" experimental in
  {
    context_management;
    reasoning_mode = as_string (pick "reasoningMode");
    reasoning_context = as_string (pick "reasoningContext");
    persistent_deadline =
      as_string (field "deadline" persistent);
    persistent_requested = persistent <> None;
  }

(* http.body.reasoning.mode (supportsEffortUpdates body check) *)
let body_reasoning_mode overlay =
  let field name = function
    | Some (Json.Object fields) -> List.assoc_opt name fields
    | _ -> None
  in
  match field "mode" (field "reasoning" overlay) with
  | Some (Json.String s) -> Some s
  | _ -> None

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

(* Hosted declarations carried on tool definitions themselves
   (ToolDefinition.native): native.<key> is the wire declaration
   for that provider family (openai/alibaba/meta/...); a native
   tool without this family's key is unsupported on the route
   (open-responses lowerTool invalidRequest wording). *)
let hosted_of_tools ~key ~protocol_name tools =
  List.filter_map
    (fun (tool : Provider_openai.tool) ->
      match tool.native with
      | None -> None
      | Some (Message.Object fields) -> (
          match List.assoc_opt key fields with
          | Some (Message.Object _ as native) -> Some native
          | _ ->
              failwith
                (Printf.sprintf "%s does not support provider-native tool %s"
                   protocol_name tool.name))
      | Some _ ->
          failwith
            (Printf.sprintf "%s does not support provider-native tool %s"
               protocol_name tool.name))
    tools

(* --- hosted-tool protocol validation + namespace projection --- *)

type hosted_kind =
  | Hosted_responses (* OpenAI Responses native hosted tools *)
  | Hosted_open_responses (* opt-in servers, same vocabulary *)
  | Hosted_alibaba_responses
  | Hosted_meta_responses
  | Hosted_meta_messages
  | Hosted_anthropic (* server tools: type <name>_<date>, name *)
  | Hosted_gemini (* sibling tool objects *)
  | Hosted_bedrock (* toolConfig toolSpec/systemTool *)
  | Hosted_chat (* chat-completions: no provider-defined tools *)
  | Hosted_mistral
  | Hosted_cohere

let hosted_type tool =
  match tool with
  | Message.Object fields -> (
      match List.assoc_opt "type" fields with
      | Some (Message.String value) -> Some value
      | _ -> None)
  | _ -> None

let hosted_name tool =
  match tool with
  | Message.Object fields -> (
      match List.assoc_opt "name" fields with
      | Some (Message.String value) -> Some value
      | _ -> None)
  | _ -> None

(* Namespace entries (openai-responses.ts lowerToolEntry): nested
   function tools get schema projection recursively, deeper levels
   flatten to leaf names, description falls back to the generic
   namespace text. *)
let project_namespace ~model_id ?sanitizer ?protocol_sanitizer tool =
  match tool with
  | Message.Object fields -> (
      let name = Option.value (hosted_name tool) ~default:"" in
      match List.assoc_opt "tools" fields with
      | Some (Message.Array entries) ->
          let rec leaves = function
            | [] -> []
            | entry :: rest -> (
                match hosted_type entry with
                | Some "namespace" -> (
                    match entry with
                    | Message.Object nested -> (
                        match List.assoc_opt "tools" nested with
                        | Some (Message.Array inner) -> leaves inner @ leaves rest
                        | _ -> leaves rest)
                    | _ -> leaves rest)
                | _ -> entry :: leaves rest)
          in
          let projected =
            List.map
              (fun entry ->
                match entry with
                | Message.Object entry_fields ->
                    let schema =
                      match
                        List.find_map
                          (fun key -> List.assoc_opt key entry_fields)
                          [ "parameters"; "input_schema"; "inputSchema" ]
                      with
                      | Some schema ->
                          message_of_json
                            (Tool_schema_projection.model_compatibility
                               ?sanitizer ?protocol_sanitizer ~model_id
                               (json_of_message schema))
                      | None ->
                          message_of_json
                            (Tool_schema_projection.model_compatibility
                               ?sanitizer ?protocol_sanitizer ~model_id
                               (Json.Object []))
                    in
                    Message.Object
                      (List.filter
                         (fun (key, _) ->
                           not
                             (List.mem key
                                [ "parameters"; "input_schema"; "inputSchema" ]))
                         entry_fields
                      @ [ ("parameters", schema) ])
                | other -> other)
              (leaves entries)
          in
          let description =
            match List.assoc_opt "description" fields with
            | Some (Message.String text) when text <> "" -> text
            | _ -> Printf.sprintf "Tools in the %s namespace." name
          in
          Message.Object
            (List.filter
               (fun (key, _) -> key <> "tools" && key <> "description")
               fields
            @ [
                ("description", Message.String description);
                ("tools", Message.Array projected);
              ])
      | _ ->
          failwith
            (Printf.sprintf
               "OpenAI Responses namespace tool %s requires a tools array"
               name))
  | _ -> tool

let anthropic_server_tool type_ =
  (* <name>_YYYYMMDD server-tool types *)
  let n = String.length type_ in
  n > 9
  && type_.[n - 9] = '_'
  && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub type_ (n - 8) 8)

(* Validate (and project namespace entries in) hosted declarations
   for one protocol. Protocols without provider-defined tools
   reject them with the original wording instead of appending the
   declaration raw. *)
let validate_hosted ~kind ~model_id ?sanitizer ?protocol_sanitizer hosted =
  List.map
    (fun tool ->
      match kind with
      | Hosted_cohere ->
          failwith "Cohere Chat does not support provider-defined tools"
      | Hosted_chat | Hosted_mistral ->
          let protocol =
            if kind = Hosted_chat then "OpenAI Chat" else "Mistral Chat"
          in
          failwith
            (Printf.sprintf "%s does not support provider-native tool %s"
               protocol
               (Option.value (hosted_name tool)
                  ~default:(Option.value (hosted_type tool) ~default:"")))
      | Hosted_responses | Hosted_open_responses -> (
          match hosted_type tool with
          | Some "namespace" ->
              project_namespace ~model_id ?sanitizer ?protocol_sanitizer tool
          | Some _ -> tool
          | None ->
              failwith "OpenAI Responses hosted tool requires a type")
      | Hosted_alibaba_responses -> (
          match hosted_type tool with
          | Some ("web_search" | "web_extractor" | "code_interpreter") -> tool
          | Some other ->
              failwith
                (Printf.sprintf
                   "Alibaba Responses does not support provider-native tool %s"
                   other)
          | None ->
              failwith "Alibaba Responses hosted tool requires a type")
      | Hosted_meta_responses -> (
          match hosted_type tool with
          | Some ("web_search" | "image_generation") -> tool
          | Some other ->
              failwith
                (Printf.sprintf
                   "Meta Responses does not support provider-native tool %s"
                   other)
          | None -> failwith "Meta Responses hosted tool requires a type")
      | Hosted_meta_messages -> (
          match hosted_type tool with
          | Some "web_search" -> tool
          | Some other ->
              failwith
                (Printf.sprintf
                   "Meta Messages does not support provider-native tool %s"
                   other)
          | None -> failwith "Meta Messages hosted tool requires a type")
      | Hosted_anthropic -> (
          match (hosted_type tool, hosted_name tool) with
          | Some type_, Some _ when anthropic_server_tool type_ -> tool
          | Some type_, _ ->
              failwith
                (Printf.sprintf
                   "Anthropic Messages does not support provider-native tool %s"
                   type_)
          | None, _ ->
              failwith "Anthropic Messages hosted tool requires a type")
      | Hosted_gemini -> (
          match tool with
          | Message.Object fields
            when List.exists
                   (fun (key, _) ->
                     List.mem key
                       [
                         "googleSearch";
                         "codeExecution";
                         "urlContext";
                         "googleMaps";
                         "computerUse";
                         "googleSearchRetrieval";
                       ])
                   fields ->
              tool
          | _ ->
              failwith
                "Gemini does not support provider-native tool declarations \
                 without a hosted tool key")
      | Hosted_bedrock -> (
          match tool with
          | Message.Object fields
            when List.mem_assoc "toolSpec" fields
                 || List.mem_assoc "systemTool" fields ->
              tool
          | _ ->
              failwith
                "Bedrock Converse hosted tools must be toolSpec or systemTool \
                 entries"))
    hosted

(* Effort override feeding: catalog/config capability wins; a
   settings compatibility.supportsEffortUpdates is the same flag
   spelled in merged settings. *)
let effort_override (model : Models_catalog.model_info) settings =
  match model.capabilities.reasoning_updates with
  | Some _ as value -> value
  | None ->
      let field name = function
        | Some (Json.Object fields) -> List.assoc_opt name fields
        | _ -> None
      in
      (match field "compatibility" settings with
       | Some (Json.Object fields) -> (
           match List.assoc_opt "supportsEffortUpdates" fields with
           | Some (Json.Bool value) -> Some value
           | _ -> None)
       | _ -> None)
