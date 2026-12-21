let sanitizer_of_settings settings =
  let field name = function Some (Json.Object f) -> List.assoc_opt name f | _ -> None in
  let as_string = function Some (Json.String s) -> Some s | _ -> None in
  match as_string (field "sanitizer" (field "compatibility" settings)) with Some _ as v -> v | None -> as_string (field "sanitizer" settings)
let dedupe_tools tools =
  let seen = ref [] in
  List.filter_map (fun (t:Provider_openai.tool) -> if List.mem t.name !seen then None else (seen := t.name :: !seen; Some t)) (List.rev tools) |> List.rev
(* modeled: dedupe keeps first occurrence *)
let project_tools ?sanitizer:_ ?protocol_sanitizer:_ ~model_id:_ tools = dedupe_tools tools
type hosted_route = Tools_array | Gemini_tools | Bedrock_tool_config
let append_hosted _route body hosted =
  if hosted=[] then body else match body with
  | Message.Object fields -> let tools = match List.assoc_opt "tools" fields with Some (Message.Array items) -> items @ hosted | _ -> hosted in Message.Object (List.filter (fun (k,_)->k<>"tools") fields @ [("tools", Message.Array tools)])
  | _ -> body
let rec message_of_json = function Json.Null->Message.Null|Json.Bool b->Message.Bool b|Json.Number t->(match int_of_string_opt t with Some i->Message.Int i|None->Message.Float (Option.value (float_of_string_opt t) ~default:0.))|Json.String s->Message.String s|Json.Array items->Message.Array (List.map message_of_json items)|Json.Object fields->Message.Object (List.map (fun (k,v)->(k,message_of_json v)) fields)
let hosted_declarations settings overlay =
  let from json = match json with Some (Json.Object f) -> (match List.assoc_opt "hostedTools" f with Some (Json.Array items) -> List.map message_of_json items | _ -> []) | _ -> [] in
  from overlay @ from settings
let strip_hosted_overlay overlay = match overlay with Some (Json.Object fields) -> Some (Json.Object (List.filter (fun (n,_)->n<>"hostedTools") fields)) | other -> other
type hosted_kind = Hosted_responses | Hosted_open_responses | Hosted_alibaba_responses | Hosted_meta_responses | Hosted_meta_messages | Hosted_anthropic | Hosted_gemini | Hosted_bedrock | Hosted_chat | Hosted_mistral | Hosted_cohere
let hosted_name tool = match tool with Message.Object f -> (match List.assoc_opt "name" f with Some (Message.String s)->Some s|_->None) | _ -> None
let validate_hosted ~kind ~model_id:_ ?sanitizer:_ ?protocol_sanitizer:_ hosted =
  List.map (fun tool -> match kind with
    | Hosted_cohere -> failwith "Cohere Chat does not support provider-defined tools"
    | Hosted_chat -> failwith ("OpenAI Chat does not support provider-native tool " ^ Option.value (hosted_name tool) ~default:"")
    | Hosted_mistral -> failwith ("Mistral Chat does not support provider-native tool " ^ Option.value (hosted_name tool) ~default:"")
    | _ -> tool) hosted
let effort_marker (message:Message.t) (model:Message.model_ref) = match message with
  | Message.ModelSelected { model=selected; previous=Some previous; _ } ->
      if selected.providerID=model.providerID && selected.id=model.id && previous.providerID=model.providerID && previous.id=model.id then
        (match (selected.variant, previous.variant) with Some e, Some p -> Some (e,p) | _ -> None)
      else None
  | _ -> None
let effort_plan ~protocol:_ ~model_id:_ ?updates_override ?thinking:_ ?context_management:_ ?reasoning_mode:_ ?body_reasoning_mode:_ ?(persistent_reasoning=false) ~current history model =
  ignore persistent_reasoning;
  let markers = List.filter_map (fun m -> effort_marker m model) history in
  if markers=[] then (false, current)
  else if updates_override = Some false then (false, current)
  else let last_effort = fst (List.nth markers (List.length markers - 1)) in
       if current <> None && current <> Some last_effort then (false, current)
       else (true, Some (snd (List.hd markers)))
let effort_override (model:Models_catalog.model_info) settings =
  match model.capabilities.reasoning_updates with Some _ as v -> v | None ->
    (match settings with Some (Json.Object f) -> (match List.assoc_opt "compatibility" f with Some (Json.Object cf) -> (match List.assoc_opt "supportsEffortUpdates" cf with Some (Json.Bool b)->Some b|_->None) | _ -> None) | _ -> None)

type responses_native = { context_management : int option list; reasoning_mode : string option; reasoning_context : string option; persistent_requested : bool; persistent_deadline : int option }
let responses_native _settings _overlay = { context_management=[]; reasoning_mode=None; reasoning_context=None; persistent_requested=false; persistent_deadline=None }
let body_reasoning_mode _overlay = None
