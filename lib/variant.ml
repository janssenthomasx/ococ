(* Mirrors core/src/variant.ts of opencode: reasoning variant
   spellings per provider package/API dialect. resolve() picks the
   protocol for the model's package (provider-packages table, with
   provider-specific dialect overrides and AI SDK packages), then
   combines the toggle "none" variant with the effort (or budget)
   variants, deduplicated by id. *)

type support =
  | Effort of string list option
  | Toggle
  | Budget_tokens of { min : int option; max : int option }

type model = {
  provider_id : string;
  id : string;
  model_id : string option;
  package : string option;
  limit_output : int;
}

type variant = {
  id : string;
  settings : Json.t option;
  body : Json.t option;
}

(* Reasoning controls in models.dev v2's shape, where [default] is
   the provider default rather than a variant. *)
let supports reasoning =
  let bool_field key =
    match Json.find key reasoning with Some (Json.Bool b) -> b | _ -> false
  in
  if not (bool_field "supported") then []
  else
    (if bool_field "toggle" then [ Toggle ] else [])
    @ (match Json.find "effort" reasoning with
       | Some (Json.Array values) ->
           [
             Effort
               (Some
                  (List.filter_map
                     (function
                       | Json.String "default" -> None
                       | Json.String value -> Some value
                       | _ -> None)
                     values));
           ]
       | _ -> [])
    @
    match Json.find "budget" reasoning with
    | Some budget ->
        [
          Budget_tokens
            {
              min = Option.bind (Json.find "min" budget) Json.as_int;
              max = Option.bind (Json.find "max" budget) Json.as_int;
            };
        ]
    | None -> []

(* --- overlay helpers --- *)

type overlay = { o_settings : Json.t option; o_body : Json.t option }

let no_overlay = { o_settings = None; o_body = None }
let settings_overlay fields = { no_overlay with o_settings = Some (Json.Object fields) }
let body_overlay fields = { no_overlay with o_body = Some (Json.Object fields) }

let merge_json base overlay =
  match (base, overlay) with
  | None, other -> other
  | other, None -> other
  | Some (Json.Object base_fields), Some (Json.Object overlay_fields) ->
      Some
        (Json.Object
           (List.filter
              (fun (key, _) -> not (List.mem_assoc key overlay_fields))
              base_fields
           @ overlay_fields))
  | _, (Some _ as other) -> other

let merge_overlay a b =
  {
    o_settings = merge_json a.o_settings b.o_settings;
    o_body = merge_json a.o_body b.o_body;
  }

let variant id overlay =
  { id; settings = overlay.o_settings; body = overlay.o_body }

let efforts values spell = List.map (fun effort -> variant effort (spell effort)) values

let toggle off on = [ variant "none" off; variant "thinking" on ]

let str value = Json.String value
let int value = Json.Number (string_of_int value)
let bool value = Json.Bool value

let thinking type_ extra =
  settings_overlay [ ("thinking", Json.Object (("type", str type_) :: extra)) ]

let thinking_budget tokens = thinking "enabled" [ ("budgetTokens", int tokens) ]
let thinking_body type_ = body_overlay [ ("thinking", Json.Object [ ("type", str type_) ]) ]
let reasoning_effort effort = settings_overlay [ ("reasoningEffort", str effort) ]
let reasoning_enabled enabled =
  settings_overlay [ ("reasoning", Json.Object [ ("enabled", bool enabled) ]) ]

let enable_thinking enabled = settings_overlay [ ("enableThinking", bool enabled) ]

let chat_template kwargs =
  body_overlay [ ("chat_template_kwargs", Json.Object kwargs) ]

let template_toggle key =
  toggle (chat_template [ (key, bool false) ]) (chat_template [ (key, bool true) ])

let efforts_default = [ "low"; "medium"; "high" ]
let encrypted_reasoning = Json.Array [ str "reasoning.encrypted_content" ]

let adaptive_thinking =
  Json.Object [ ("type", str "adaptive"); ("display", str "summarized") ]

let anthropic_output_token_max = 32_000
let alibaba_thinking_budget_max = 64_000

let model_id model = Option.value model.model_id ~default:model.id

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let starts_with value prefix =
  String.length value >= String.length prefix
  && String.sub value 0 (String.length prefix) = prefix

let budgets model min_budget max_budget spell ceiling =
  let ceiling = Option.value ceiling ~default:model.limit_output in
  let maximum =
    min
      (Option.value max_budget ~default:(ceiling - 1))
      (min (model.limit_output - 1) (ceiling - 1))
  in
  if maximum <= 0 then []
  else
    let high =
      min (max (Option.value min_budget ~default:0) ((maximum + 1) / 2)) maximum
    in
    [ variant "high" (spell high); variant "max" (spell maximum) ]

(* --- Claude version recognition --- *)

type claude_info = {
  family : string option;
  major : int;
  minor : int;
  manual : bool;
  always : bool;
}

let families = [ "opus"; "sonnet"; "haiku"; "fable"; "mythos" ]

let parse_digits value start =
  let rec go i =
    if i < String.length value && value.[i] >= '0' && value.[i] <= '9' then
      go (i + 1)
    else i
  in
  let stop = go start in
  if stop = start then None
  else Some (int_of_string (String.sub value start (stop - start)), stop)

(* Optional [.-]minor after a major version at [start]. *)
let parse_minor value start =
  if
    start < String.length value
    && (value.[start] = '.' || value.[start] = '-')
  then
    match parse_digits value (start + 1) with
    | Some (minor, stop) -> (minor, stop)
    | None -> (0, start)
  else (0, start)

let claude_info model =
  let id = String.lowercase_ascii (model_id model) in
  let length = String.length id in
  (* (?:claude-)?(family)-(\d+)(?:[.-](\d+))? *)
  let family_first =
    let rec scan i =
      if i >= length then None
      else
        let at_family =
          List.find_map
            (fun family ->
              if starts_with (String.sub id i (length - i)) (family ^ "-") then
                match parse_digits id (i + String.length family + 1) with
                | Some (major, stop) ->
                    let minor, _ = parse_minor id stop in
                    Some (family, major, minor)
                | None -> None
              else None)
            families
        in
        match at_family with Some _ as hit -> hit | None -> scan (i + 1)
    in
    scan 0
  in
  (* claude-(\d+)(?:[.-](\d+))?-(family) *)
  let version_first =
    let rec scan i =
      if i + 7 > length then None
      else if String.sub id i 7 <> "claude-" then scan (i + 1)
      else
        match parse_digits id (i + 7) with
        | None -> scan (i + 1)
        | Some (major, stop) ->
            let minor, stop = parse_minor id stop in
            if stop < length && id.[stop] = '-' then
              match
                List.find_opt
                  (fun family ->
                    starts_with
                      (String.sub id (stop + 1) (length - stop - 1))
                      family)
                  families
              with
              | Some family -> Some (family, major, minor)
              | None -> scan (i + 1)
            else scan (i + 1)
    in
    scan 0
  in
  let family, major, minor =
    match (family_first, version_first) with
    | Some (family, major, minor), _ -> (Some family, major, minor)
    | None, Some (family, major, minor) -> (Some family, major, minor)
    | None, None -> (None, 0, 0)
  in
  {
    family;
    major;
    minor;
    manual = (major = 3 && minor = 7) || (major = 4 && minor < 6);
    always =
      family = Some "fable" || family = Some "mythos"
      || contains id "mythos-preview";
  }

let manual_thinking model =
  let tokens = min 16_000 (model.limit_output - 1) in
  if tokens < 1024 then None else Some (thinking_budget tokens)

(* --- protocols --- *)

type protocol = model -> support -> support list -> variant list

let openai_chat _model support _supports =
  match support with
  | Effort values -> efforts (Option.value values ~default:efforts_default) reasoning_effort
  | _ -> []

(* Vertex MaaS models switch thinking through the chat template. *)
let vertex_chat model support supports =
  match support with
  | Toggle ->
      template_toggle
        (if contains (String.lowercase_ascii (model_id model)) "deepseek" then
           "thinking"
         else "enable_thinking")
  | _ -> openai_chat model support supports

let responses_effort effort =
  settings_overlay
    [
      ("reasoningEffort", str effort);
      ("reasoningSummary", str "auto");
      ("include", encrypted_reasoning);
    ]

let openai_responses _model support _supports =
  match support with
  | Effort values ->
      efforts
        (Option.value values
           ~default:([ "none"; "minimal" ] @ efforts_default @ [ "xhigh" ]))
        responses_effort
  | _ -> []

let open_responses _model support _supports =
  match support with
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) responses_effort
  | _ -> []

let google_interactions _model support supports =
  match support with
  | Toggle when List.for_all (fun s -> s = Toggle) supports ->
      (* Budget models such as Gemini 2.5 do not accept "minimal". *)
      toggle
        (settings_overlay [ ("thinkingLevel", str "minimal") ])
        (settings_overlay
           [ ("thinkingLevel", str "high"); ("thinkingSummaries", str "auto") ])
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) (fun effort ->
          settings_overlay
            [ ("thinkingLevel", str effort); ("thinkingSummaries", str "auto") ])
  | _ -> []

let google_interactions_images _model support supports =
  let level value =
    settings_overlay
      [ ("generation_config", Json.Object [ ("thinking_level", str value) ]) ]
  in
  match support with
  | Toggle when List.for_all (fun s -> s = Toggle) supports ->
      toggle (level "minimal") (level "high")
  | Effort values -> efforts (Option.value values ~default:efforts_default) level
  | _ -> []

let rec anthropic_messages model support supports =
  let info = claude_info model in
  let opus45 = info.family = Some "opus" && info.major = 4 && info.minor = 5 in
  match support with
  | Effort values ->
      if info.manual && not opus45 then
        anthropic_messages model
          (Budget_tokens { min = Some 1024; max = None })
          supports
      else
        let enabled =
          if opus45 then manual_thinking model
          else Some (settings_overlay [ ("thinking", adaptive_thinking) ])
        in
        (match enabled with
         | None -> []
         | Some enabled ->
             let defaults =
               if info.major = 4 && info.minor = 6 then efforts_default @ [ "max" ]
               else efforts_default @ [ "xhigh"; "max" ]
             in
             let values =
               List.filter
                 (fun effort -> (not info.always) || effort <> "none")
                 (Option.value values ~default:defaults)
             in
             efforts values (fun effort ->
                 if effort = "none" then thinking "disabled" []
                 else
                   merge_overlay enabled
                     (settings_overlay [ ("effort", str effort) ])))
  | Toggle ->
      if info.always then []
      else
        let enabled =
          if info.manual then manual_thinking model
          else Some (settings_overlay [ ("thinking", adaptive_thinking) ])
        in
        (match enabled with
         | None -> []
         | Some enabled -> toggle (thinking "disabled" []) enabled)
  | Budget_tokens { min; max } ->
      budgets model min max thinking_budget (Some anthropic_output_token_max)

let cloudflare_ai_gateway model support supports =
  let id = model_id model in
  if starts_with id "openai/" then openai_responses model support supports
  else if starts_with id "anthropic/" then anthropic_messages model support supports
  else openai_chat model support supports

let deepseek_chat _model support _supports =
  match support with
  | Effort values ->
      efforts
        (Option.value values ~default:[ "low"; "high"; "max" ])
        (fun effort ->
          if effort = "none" then thinking_body "disabled"
          else merge_overlay (reasoning_effort effort) (thinking_body "enabled"))
  | Toggle -> toggle (thinking_body "disabled") (thinking_body "enabled")
  | Budget_tokens _ -> []

let nvidia_chat model support supports =
  let id = String.lowercase_ascii (model_id model) in
  if contains id "deepseek-v4" then
    match support with
    | Toggle -> template_toggle "thinking"
    | Effort values ->
        efforts
          (Option.value values ~default:[ "none"; "high"; "max" ])
          (fun effort ->
            if effort = "none" then chat_template [ ("thinking", bool false) ]
            else
              chat_template
                [ ("thinking", bool true); ("reasoning_effort", str effort) ])
    | Budget_tokens _ -> []
  else if contains id "kimi-k2.6" || contains id "kimi-k2-6" then
    template_toggle "thinking"
  else if contains id "kimi-k3" then
    match support with
    | Toggle -> template_toggle "thinking"
    | Effort values ->
        efforts (Option.value values ~default:[ "low"; "high"; "max" ]) reasoning_effort
    | Budget_tokens _ -> []
  else if contains id "minimax-m3" then
    toggle
      (chat_template [ ("thinking_mode", str "disabled") ])
      (chat_template [ ("thinking_mode", str "enabled") ])
  else if contains id "glm" then
    toggle
      (chat_template [ ("enable_thinking", bool false) ])
      (chat_template [ ("enable_thinking", bool true); ("clear_thinking", bool false) ])
  else
    let toggle_only =
      contains id "qwen" || contains id "gemma" || contains id "nemotron"
    in
    match support with
    | Effort values ->
        if toggle_only && values = None then template_toggle "enable_thinking"
        else openai_chat model support supports
    | Toggle -> template_toggle "enable_thinking"
    | Budget_tokens { min; max } ->
        budgets model min max
          (fun tokens ->
            body_overlay
              [
                ( "chat_template_kwargs",
                  Json.Object [ ("enable_thinking", bool true) ] );
                ("reasoning_budget", int tokens);
              ])
          None

(* Workers AI ignores or rejects reasoning_effort "none" on most
   models; both template keys are sent. *)
let workers_ai_template enabled =
  body_overlay
    [
      ( "chat_template_kwargs",
        Json.Object
          [ ("enable_thinking", bool enabled); ("thinking", bool enabled) ] );
    ]

let workers_ai_chat _model support _supports =
  match support with
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) (fun effort ->
          if effort = "none" then workers_ai_template false
          else reasoning_effort effort)
  | Toggle -> toggle (workers_ai_template false) (workers_ai_template true)
  | Budget_tokens _ -> []

let baseten_template enable =
  body_overlay [ ("chat_template_args", Json.Object [ ("enable_thinking", bool enable) ]) ]

let baseten_chat model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  match support with
  | Effort values ->
      let glm =
        contains id "glm-5.2" || contains id "glm-5-2" || contains id "glm-5p2"
      in
      efforts (Option.value values ~default:efforts_default) (fun effort ->
          let overlay = reasoning_effort effort in
          let overlay =
            if glm then merge_overlay overlay (baseten_template (effort <> "none"))
            else overlay
          in
          if contains id "deepseek-v4-pro-0813" && effort <> "none" then
            merge_overlay overlay (thinking_body "enabled")
          else overlay)
  | Toggle -> toggle (baseten_template false) (baseten_template true)
  | Budget_tokens _ -> []

let deepinfra_chat model support supports =
  let id = String.lowercase_ascii (model_id model) in
  (* /kimi[-.]?k2[.-]7-code/i *)
  let kimi_k27 =
    List.exists (contains id)
      [ "kimi-k2.7-code"; "kimi-k2-7-code"; "kimik2.7-code"; "kimik2-7-code";
        "kimi.k2.7-code"; "kimi.k2-7-code" ]
  in
  if kimi_k27 then []
  else
    match support with
    | Effort _ -> openai_chat model support supports
    | Toggle ->
        toggle
          (body_overlay [ ("reasoning", Json.Object [ ("enabled", bool false) ]) ])
          (body_overlay [ ("reasoning", Json.Object [ ("enabled", bool true) ]) ])
    | Budget_tokens _ -> []

let openai_compatible model support supports =
  if model.provider_id = "nvidia" then nvidia_chat model support supports
  else openai_chat model support supports

let venice_chat _model support _supports =
  match support with
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) reasoning_effort
  | Toggle -> toggle (reasoning_enabled false) (reasoning_enabled true)
  | Budget_tokens _ -> []

let moonshot_chat model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  let toggleable =
    List.exists (contains id) [ "k2.5"; "k2-5"; "k2.6"; "k2-6" ]
  in
  let fixed =
    List.exists (contains id) [ "k2-thinking"; "k2.7-code"; "k2-7-code" ]
  in
  if fixed then []
  else if
    toggleable
    && (support = Toggle || (match support with Effort None -> true | _ -> false))
  then toggle (thinking "disabled" []) (thinking "enabled" [])
  else if toggleable then []
  else
    match support with
    | Effort values ->
        efforts (Option.value values ~default:[ "low"; "high"; "max" ]) reasoning_effort
    | _ -> []

let alibaba_chat model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  let fixed =
    List.exists (contains id)
      [ "-thinking"; "qwq"; "deepseek-r1"; "minimax-m2" ]
  in
  match support with
  | Effort values ->
      if fixed && values = None then []
      else
        let hosted = contains id "glm" || contains id "deepseek" in
        let values =
          Option.value values
            ~default:(if hosted then [ "high"; "max" ] else [ "low"; "medium"; "xhigh" ])
        in
        efforts values (fun effort ->
            if effort = "none" then enable_thinking false
            else
              settings_overlay
                [ ("enableThinking", bool true); ("reasoningEffort", str effort) ])
  | Toggle -> toggle (enable_thinking false) (enable_thinking true)
  | Budget_tokens { min; max } ->
      budgets model min max
        (fun tokens ->
          settings_overlay
            [ ("enableThinking", bool true); ("thinkingBudget", int tokens) ])
        (Some alibaba_thinking_budget_max)

let zai_chat model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  (* /glm-?(\d+)(?:(?:[.-]|p)(\d+))?/ *)
  let version =
    let rec scan i =
      if i + 3 > String.length id then None
      else if String.sub id i 3 <> "glm" then scan (i + 1)
      else
        let start = if i + 3 < String.length id && id.[i + 3] = '-' then i + 4 else i + 3 in
        match parse_digits id start with
        | None -> scan (i + 1)
        | Some (major, stop) ->
            let minor =
              if
                stop < String.length id
                && (id.[stop] = '.' || id.[stop] = '-' || id.[stop] = 'p')
              then
                match parse_digits id (stop + 1) with
                | Some (minor, _) -> minor
                | None -> 0
              else 0
            in
            Some (major, minor)
    in
    scan 0
  in
  let major, minor = Option.value version ~default:(0, 0) in
  let coding =
    match model.package with
    | Some package -> contains package "zai-coding-plan"
    | None -> false
  in
  let latest =
    coding || version = None || major > 5 || (major = 5 && minor >= 3)
  in
  let effort = major = 5 && minor = 2 in
  if
    support = Toggle
    || ((not latest) && (not effort)
        && (match support with Effort None -> true | _ -> false))
  then
    if latest then []
    else
      toggle (thinking "disabled" [])
        (thinking "enabled" [ ("clear_thinking", bool false) ])
  else
    match support with
    | Effort values ->
        efforts
          (Option.value values
             ~default:(if latest then [ "low"; "high"; "max" ] else [ "high"; "max" ]))
          (fun value ->
            if value = "none" || value = "minimal" then thinking "disabled" []
            else
              settings_overlay
                [
                  ( "thinking",
                    Json.Object
                      [ ("type", str "enabled"); ("clear_thinking", bool false) ] );
                  ("reasoningEffort", str value);
                ])
    | _ -> []

let minimax_messages model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  (* /minimax[-.]?m2(?:[.-]|$)/i *)
  let m2 =
    List.exists
      (fun prefix ->
        let rec scan i =
          if i + String.length prefix > String.length id then false
          else if String.sub id i (String.length prefix) = prefix then
            let after = i + String.length prefix in
            after >= String.length id || id.[after] = '.' || id.[after] = '-'
          else scan (i + 1)
        in
        scan 0)
      [ "minimax-m2"; "minimaxm2"; "minimax.m2" ]
  in
  if m2 then []
  else
    let configurable =
      support = Toggle || (match support with Effort None -> true | _ -> false)
    in
    if not configurable then []
    else toggle (thinking "disabled" []) (thinking "adaptive" [])

let moonshot_messages model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  (* /kimi[-.]?k2/i *)
  let k2 =
    List.exists (contains id) [ "kimi-k2"; "kimik2"; "kimi.k2" ]
  in
  match support with
  | Effort values when not k2 ->
      efforts
        (Option.value values ~default:[ "low"; "high"; "max" ])
        (fun effort -> settings_overlay [ ("effort", str effort) ])
  | _ -> []

let alibaba_messages model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  match support with
  | Effort values ->
      let hosted = contains id "glm" || contains id "deepseek" in
      let values =
        Option.value values
          ~default:(if hosted then [ "high"; "max" ] else [ "low"; "medium"; "xhigh" ])
      in
      efforts values (fun effort ->
          if effort = "none" then thinking "disabled" []
          else
            merge_overlay (thinking "enabled" [])
              (settings_overlay [ ("effort", str effort) ]))
  | Toggle -> toggle (thinking "disabled" []) (thinking "enabled" [])
  | Budget_tokens { min; max } ->
      budgets model min max thinking_budget (Some alibaba_thinking_budget_max)

let zai_messages model support _supports =
  let id = String.lowercase_ascii (model_id model) in
  let forced =
    List.exists (contains id) [ "glm-5.3"; "glm-5-3"; "glm-5p3" ]
  in
  match support with
  | Effort values ->
      efforts
        (Option.value values
           ~default:(if forced then [ "low"; "high"; "max" ] else [ "high"; "max" ]))
        (fun effort ->
          merge_overlay
            (thinking
               (if effort = "none" || effort = "minimal" then "disabled"
                else "enabled")
               [])
            (settings_overlay [ ("effort", str effort) ]))
  | Toggle ->
      if forced then [] else toggle (thinking "disabled" []) (thinking "enabled" [])
  | Budget_tokens _ -> []

let gemini model support _supports =
  let config fields =
    settings_overlay [ ("thinkingConfig", Json.Object fields) ]
  in
  match support with
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) (fun effort ->
          config [ ("includeThoughts", bool true); ("thinkingLevel", str effort) ])
  | Toggle ->
      toggle
        (config [ ("includeThoughts", bool false); ("thinkingBudget", int 0) ])
        (config [ ("includeThoughts", bool true); ("thinkingBudget", int (-1)) ])
  | Budget_tokens { min; max } ->
      budgets model min max
        (fun tokens ->
          config [ ("includeThoughts", bool true); ("thinkingBudget", int tokens) ])
        None

let openrouter model support _supports =
  match support with
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) (fun effort ->
          settings_overlay [ ("reasoning", Json.Object [ ("effort", str effort) ]) ])
  | Toggle -> toggle (reasoning_enabled false) (reasoning_enabled true)
  | Budget_tokens { min; max } ->
      budgets model min max
        (fun tokens ->
          settings_overlay
            [ ("reasoning", Json.Object [ ("max_tokens", int tokens) ]) ])
        None

let bedrock_converse model support _supports =
  let id = model_id model in
  let claude = contains id "anthropic" in
  let fields fields =
    body_overlay [ ("additionalModelRequestFields", Json.Object fields) ]
  in
  match support with
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) (fun effort ->
          if claude then
            fields
              ((if (claude_info model).manual then []
                else [ ("thinking", adaptive_thinking) ])
              @ [ ("output_config", Json.Object [ ("effort", str effort) ]) ])
          else if contains id "openai.gpt-oss" then
            fields [ ("reasoning_effort", str effort) ]
          else if contains id "openai." || contains id "xai." then
            fields [ ("reasoning", Json.Object [ ("effort", str effort) ]) ]
          else
            fields
              [
                ( "reasoningConfig",
                  Json.Object
                    [ ("type", str "enabled"); ("maxReasoningEffort", str effort) ] );
              ])
  | Toggle ->
      if claude then
        toggle
          (fields [ ("thinking", Json.Object [ ("type", str "disabled") ]) ])
          (fields [ ("thinking", adaptive_thinking) ])
      else
        toggle
          (fields [ ("reasoningConfig", Json.Object [ ("type", str "disabled") ]) ])
          (fields [ ("reasoningConfig", Json.Object [ ("type", str "enabled") ]) ])
  | Budget_tokens { min; max } ->
      budgets model min max
        (if claude then thinking_budget
         else
           fun tokens ->
             fields
               [
                 ( "reasoningConfig",
                   Json.Object
                     [ ("type", str "enabled"); ("budgetTokens", int tokens) ] );
               ])
        (Some (if claude then anthropic_output_token_max else model.limit_output))

let cohere model support _supports =
  match support with
  | Effort _ -> []
  | Toggle -> toggle (thinking "disabled" []) (thinking "enabled" [])
  | Budget_tokens { min; max } ->
      budgets model min max
        (fun tokens -> thinking "enabled" [ ("tokenBudget", int tokens) ])
        None

let rec vercel_chat model support supports =
  match support with
  | Effort _ -> openai_chat model support supports
  | Toggle -> toggle (thinking "disabled" []) (thinking "adaptive" [])
  | Budget_tokens { min; max } ->
      budgets model min max thinking_budget
        (Some
           (if starts_with (model_id model) "alibaba/" then
              alibaba_thinking_budget_max
            else model.limit_output))

and vercel_messages model support supports =
  if starts_with (model_id model) "anthropic/" then
    anthropic_messages model support supports
  else vercel_chat model support supports

let vercel_gateway model support supports =
  let id = model_id model in
  if starts_with id "openai/gpt-" then openai_responses model support supports
  else if starts_with id "spacexai/grok-" then open_responses model support supports
  else vercel_messages model support supports

let vercel_responses model support supports =
  if starts_with (model_id model) "openai/gpt-" then
    openai_responses model support supports
  else open_responses model support supports

let sap_ai_core model support _supports =
  let id = model_id model in
  let sap fields = settings_overlay [ ("modelParams", Json.Object fields) ] in
  match support with
  | Effort values ->
      efforts (Option.value values ~default:efforts_default) (fun effort ->
          if contains id "anthropic" then
            sap
              [
                ( "additionalModelRequestFields",
                  Json.Object
                    ((if (claude_info model).manual then []
                      else [ ("thinking", adaptive_thinking) ])
                    @ [ ("output_config", Json.Object [ ("effort", str effort) ]) ]) );
              ]
          else if contains id "gemini" then
            sap
              [
                ( "thinkingConfig",
                  Json.Object
                    [ ("includeThoughts", bool true); ("thinkingLevel", str effort) ] );
              ]
          else if contains id "amazon--nova" then
            sap
              [
                ( "additionalModelRequestFields",
                  Json.Object
                    [ ("output_config", Json.Object [ ("effort", str effort) ]) ] );
              ]
          else sap [ ("reasoning_effort", str effort) ])
  | Toggle ->
      if contains id "gemini" then
        toggle
          (sap
             [
               ( "thinkingConfig",
                 Json.Object
                   [ ("includeThoughts", bool false); ("thinkingBudget", int 0) ] );
             ])
          (sap
             [
               ( "thinkingConfig",
                 Json.Object
                   [ ("includeThoughts", bool true); ("thinkingBudget", int (-1)) ] );
             ])
      else if contains id "cohere" then
        toggle
          (sap [ ("thinking", Json.Object [ ("type", str "disabled") ]) ])
          (sap [ ("thinking", Json.Object [ ("type", str "enabled") ]) ])
      else if contains id "amazon--nova" then
        toggle
          (sap
             [
               ( "additionalModelRequestFields",
                 Json.Object
                   [ ("thinking", Json.Object [ ("type", str "disabled") ]) ] );
             ])
          (sap
             [
               ( "additionalModelRequestFields",
                 Json.Object
                   [ ("thinking", Json.Object [ ("type", str "enabled") ]) ] );
             ])
      else if contains id "anthropic" then
        toggle
          (sap
             [
               ( "additionalModelRequestFields",
                 Json.Object
                   [ ("thinking", Json.Object [ ("type", str "disabled") ]) ] );
             ])
          (sap
             [
               ( "additionalModelRequestFields",
                 Json.Object [ ("thinking", adaptive_thinking) ] );
             ])
      else []
  | Budget_tokens { min; max } ->
      if contains id "anthropic" then
        budgets model min max
          (fun tokens ->
            sap
              [
                ( "additionalModelRequestFields",
                  Json.Object
                    [
                      ( "thinking",
                        Json.Object
                          [ ("type", str "enabled"); ("budget_tokens", int tokens) ] );
                    ] );
              ])
          (Some anthropic_output_token_max)
      else if contains id "gemini" then
        budgets model min max
          (fun tokens ->
            sap
              [
                ( "thinkingConfig",
                  Json.Object
                    [ ("includeThoughts", bool true); ("thinkingBudget", int tokens) ] );
              ])
          None
      else if contains id "cohere" then
        budgets model min max
          (fun tokens ->
            sap
              [
                ( "thinking",
                  Json.Object
                    [ ("type", str "enabled"); ("token_budget", int tokens) ] );
              ])
          None
      else []

(* gitlab-ai-provider adaptive thinking carries the effort inline. *)
let rec gitlab_anthropic model support supports =
  let info = claude_info model in
  let adaptive effort = thinking "adaptive" [ ("effort", str effort) ] in
  match support with
  | Effort values ->
      if info.manual then
        gitlab_anthropic model (Budget_tokens { min = Some 1024; max = None }) supports
      else
        let defaults =
          if info.major = 4 && info.minor = 6 then efforts_default @ [ "max" ]
          else efforts_default @ [ "xhigh"; "max" ]
        in
        efforts (Option.value values ~default:defaults) (fun effort ->
            if effort = "none" then thinking "disabled" [] else adaptive effort)
  | Toggle ->
      if info.always then []
      else
        let enabled =
          if info.manual then manual_thinking model else Some (adaptive "high")
        in
        (match enabled with
         | None -> []
         | Some enabled -> toggle (thinking "disabled" []) enabled)
  | Budget_tokens { min; max } ->
      budgets model min max thinking_budget (Some anthropic_output_token_max)

let gitlab model support supports =
  let id = String.lowercase_ascii (model_id model) in
  if starts_with id "duo-workflow" then []
  else if (claude_info model).family <> None then
    gitlab_anthropic model support supports
  else if contains id "gpt" || contains id "codex" then
    openai_chat model support supports
  else []

(* Default variant protocol by @opencode/ai API name. *)
let api_protocols =
  [
    ("chat-completions", openai_chat);
    ("responses", openai_responses);
    ("messages", anthropic_messages);
    ("generate-content", gemini);
    ("google-images", gemini);
    ("interactions", google_interactions);
    ("interactions-images", google_interactions_images);
    ("mistral-chat", openai_chat);
    ("converse", bedrock_converse);
    ("cohere-chat", cohere);
  ]

(* Provider-specific reasoning dialects. *)
let provider_api_protocols =
  [
    ("alibaba:chat-completions", alibaba_chat);
    ("alibaba:messages", alibaba_messages);
    ("baseten:chat-completions", baseten_chat);
    ("cloudflare-ai-gateway:chat-completions", cloudflare_ai_gateway);
    ("cloudflare-workers-ai:chat-completions", workers_ai_chat);
    ("deepinfra:chat-completions", deepinfra_chat);
    ("deepseek:chat-completions", deepseek_chat);
    ("digitalocean:responses", open_responses);
    ("google-vertex:chat-completions", vertex_chat);
    ("google-vertex:responses", open_responses);
    ("minimax:messages", minimax_messages);
    ("moonshotai:chat-completions", moonshot_chat);
    ("moonshotai:messages", moonshot_messages);
    ("openai-compatible:chat-completions", openai_compatible);
    ("openai-compatible:responses", open_responses);
    ("openrouter:chat-completions", openrouter);
    ("openrouter:responses", open_responses);
    ("venice:chat-completions", venice_chat);
    ("venice:responses", open_responses);
    ("vercel-ai-gateway:chat-completions", vercel_chat);
    ("vercel-ai-gateway:messages", vercel_messages);
    ("vercel-ai-gateway:responses", vercel_responses);
    ("xai:responses", open_responses);
    ("zai:chat-completions", zai_chat);
    ("zai-coding-plan:chat-completions", zai_chat);
    ("zai-coding-plan:messages", zai_messages);
  ]

let aisdk name =
  if starts_with name "aisdk:" then name else "aisdk:" ^ name

let aisdk_protocols =
  [
    (aisdk "venice-ai-sdk-provider", venice_chat);
    (aisdk "@ai-sdk/gateway", vercel_gateway);
    (aisdk "@jerome-benoit/sap-ai-provider-v2", sap_ai_core);
    (aisdk "@jerome-benoit/sap-ai-provider", sap_ai_core);
    (aisdk "gitlab-ai-provider", gitlab);
  ]

let protocol_for specifier =
  (* Multi-API root entrypoints whose dispatch differs. *)
  if specifier = "@opencode/ai/providers/vercel-ai-gateway" then
    Some vercel_gateway
  else if specifier = "@opencode/ai/providers/opencode" then None
  else
    match Provider_packages.get specifier with
    | Some spec ->
        let key = spec.provider ^ ":" ^ spec.api in
        (match List.assoc_opt key provider_api_protocols with
         | Some _ as found -> found
         | None -> List.assoc_opt spec.api api_protocols)
    | None -> List.assoc_opt specifier aisdk_protocols

let resolve ?(supports = [ Effort None ]) model =
  match Option.bind model.package protocol_for with
  | None -> []
  | Some protocol ->
      let toggle_variants =
        if List.mem Toggle supports then protocol model Toggle supports else []
      in
      let effort =
        List.find_opt (function Effort _ -> true | _ -> false) supports
      in
      let budget =
        List.find_opt (function Budget_tokens _ -> true | _ -> false) supports
      in
      let main =
        match (effort, budget) with
        | Some support, _ -> protocol model support supports
        | None, Some support -> protocol model support supports
        | None, None -> toggle_variants
      in
      let variants =
        List.filter (fun v -> v.id = "none") toggle_variants @ main
      in
      let rec dedupe seen = function
        | [] -> []
        | v :: rest ->
            if List.mem v.id seen then dedupe seen rest
            else v :: dedupe (v.id :: seen) rest
      in
      dedupe [] variants
