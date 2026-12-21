(* Scripted-face Provider3_wire: native/sanitizer/override/
   append logic real; projection, hosted validation and the
   effort plan scripted. *)

let field name = function
  | Some (Json.Object fields) -> List.assoc_opt name fields
  | _ -> None

let sanitizer_of_settings settings =
  let as_string = function Some (Json.String s) -> Some s | _ -> None in
  match as_string (field "sanitizer" (field "compatibility" settings)) with
  | Some _ as value -> value
  | None -> as_string (field "sanitizer" settings)

let project_tools ?sanitizer ?protocol_sanitizer ~model_id tools =
  Rrlog.logf
    "call.provider3.project_tools sanitizer=%s protocol_sanitizer=%s \
     model_id=%s tools=[%s]"
    (Rrlog.opt_s sanitizer) (Rrlog.opt_s protocol_sanitizer)
    (Rrlog.esc model_id) (Provider_openai.tools_s tools);
  match Rrlog.pop "project_tools" with
  | Some "empty" -> []
  | _ -> tools

type hosted_route = Tools_array | Gemini_tools | Bedrock_tool_config

let show_hosted_route = function
  | Tools_array -> "tools_array"
  | Gemini_tools -> "gemini_tools"
  | Bedrock_tool_config -> "bedrock_tool_config"

let append_hosted route body hosted =
  Rrlog.logf "call.provider3.append_hosted route=%s body=%s hosted=[%s]"
    (show_hosted_route route) (Rrlog.json_s body)
    (String.concat "," (List.map Rrlog.json_s hosted));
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

type responses_native = {
  context_management : int option list;
  reasoning_mode : string option;
  reasoning_context : string option;
  persistent_deadline : string option;
  persistent_requested : bool;
}

let responses_native settings overlay =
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
    persistent_deadline = as_string (field "deadline" persistent);
    persistent_requested = persistent <> None;
  }

let body_reasoning_mode overlay =
  match field "mode" (field "reasoning" overlay) with
  | Some (Json.String s) -> Some s
  | _ -> None

type hosted_kind =
  | Hosted_responses
  | Hosted_open_responses
  | Hosted_alibaba_responses
  | Hosted_meta_responses
  | Hosted_meta_messages
  | Hosted_anthropic
  | Hosted_gemini
  | Hosted_bedrock
  | Hosted_chat
  | Hosted_mistral

let show_hosted_kind = function
  | Hosted_responses -> "hosted_responses"
  | Hosted_open_responses -> "hosted_open_responses"
  | Hosted_alibaba_responses -> "hosted_alibaba_responses"
  | Hosted_meta_responses -> "hosted_meta_responses"
  | Hosted_meta_messages -> "hosted_meta_messages"
  | Hosted_anthropic -> "hosted_anthropic"
  | Hosted_gemini -> "hosted_gemini"
  | Hosted_bedrock -> "hosted_bedrock"
  | Hosted_chat -> "hosted_chat"
  | Hosted_mistral -> "hosted_mistral"

(* Scripted validate_hosted: identity, queue item
   "fail:<message>" raises Failure, "empty" drops all. *)
let validate_hosted ~kind ~model_id ?sanitizer ?protocol_sanitizer hosted =
  Rrlog.logf
    "call.provider3.validate_hosted kind=%s model_id=%s sanitizer=%s \
     protocol_sanitizer=%s hosted=[%s]"
    (show_hosted_kind kind) (Rrlog.esc model_id) (Rrlog.opt_s sanitizer)
    (Rrlog.opt_s protocol_sanitizer)
    (String.concat "," (List.map Rrlog.json_s hosted));
  match Rrlog.pop "validate_hosted" with
  | Some "empty" -> []
  | Some item when Rrlog.starts_with "fail:" item ->
      failwith (Rrlog.drop_prefix "fail:" item)
  | _ -> hosted

(* Scripted effort_plan: queue "effort_plan" item
   "<keep 0/1>|<frozen or ->"; default (false, current). *)
let effort_plan ~protocol ~model_id ?updates_override ?thinking
    ?context_management ?reasoning_mode ?body_reasoning_mode
    ?(persistent_reasoning = false) ~current history model =
  Rrlog.logf
    "call.provider3.effort_plan protocol=%s model_id=%s \
     updates_override=%s thinking=%s context_management=%s \
     reasoning_mode=%s body_reasoning_mode=%s persistent=%s current=%s \
     history_len=%d model=%s/%s"
    (Effort_updates.show_protocol protocol) (Rrlog.esc model_id)
    (Rrlog.bool_opt_s updates_override) (Rrlog.opt_s thinking)
    (match context_management with
     | None -> "-"
     | Some json -> Rrlog.json_s json)
    (Rrlog.opt_s reasoning_mode) (Rrlog.opt_s body_reasoning_mode)
    (Rrlog.bool_s persistent_reasoning) (Rrlog.opt_s current)
    (List.length history) (Rrlog.esc model.Message.providerID)
    (Rrlog.esc model.Message.id);
  match Rrlog.pop "effort_plan" with
  | Some item ->
      let keep = Rrlog.field item 0 = "1" in
      let frozen = Rrlog.field item 1 in
      (keep, if frozen = "" || frozen = "-" then None else Some frozen)
  | None -> (false, current)

let effort_override (model : Models_catalog.model_info) settings =
  match model.capabilities.reasoning_updates with
  | Some _ as value -> value
  | None -> (
      match field "compatibility" settings with
  | Some (Json.Object fields) -> (
      match List.assoc_opt "supportsEffortUpdates" fields with
      | Some (Json.Bool value) -> Some value
      | _ -> None)
      | _ -> None)
