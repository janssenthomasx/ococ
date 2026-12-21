(* Scripted-face Runner_provider: pure helpers are the real
   lib/runner_provider.ml logic; selection, identity,
   credential resolution, history lowering, prepare/stream
   and error mapping are scripted over Rrlog queues. *)

type route =
  | Openai_chat
  | Anthropic_messages
  | Mistral_chat
  | Cohere_chat
  | Alibaba_chat
  | Alibaba_messages

let route_to_string = function
  | Openai_chat -> "openai-chat"
  | Anthropic_messages -> "anthropic-messages"
  | Mistral_chat -> "mistral-chat"
  | Cohere_chat -> "cohere-chat"
  | Alibaba_chat -> "alibaba-chat"
  | Alibaba_messages -> "alibaba-messages"

let route_api_name = function
  | Openai_chat | Mistral_chat | Cohere_chat | Alibaba_chat ->
      "chat-completions"
  | Anthropic_messages | Alibaba_messages -> "messages"

type auth_source =
  | Stored_credential of string
  | Environment of string
  | Configured_settings
  | Keyless
  | Identity_token of string

let show_auth_source = function
  | Stored_credential id -> "stored:" ^ Rrlog.esc id
  | Environment name -> "env:" ^ Rrlog.esc name
  | Configured_settings -> "configured"
  | Keyless -> "keyless"
  | Identity_token identity -> "identity:" ^ Rrlog.esc identity

type resolved = {
  snapshot : Models_catalog.snapshot;
  model : Models_catalog.model_info;
  variant : Models_catalog.variant option;
  package : string;
  route : route;
  base_url : string;
  url : string;
  auth : Provider_transport.auth;
  auth_source : auth_source;
  credential_id : string option;
  settings : Json.t option;
  headers : (string * string) list;
  body_overlay : Json.t option;
  timeouts : Provider_transport.timeouts;
}

let show_model (model : Models_catalog.model_info) =
  Rrlog.esc model.provider_id ^ "/" ^ Rrlog.esc model.id ^ " model_id="
  ^ Rrlog.esc model.model_id ^ " family=" ^ Rrlog.opt_s model.family
  ^ " package=" ^ Rrlog.opt_s model.package

let show_snapshot (snapshot : Models_catalog.snapshot) =
  "provider=" ^ Rrlog.esc snapshot.provider.id ^ " integration="
  ^ Rrlog.opt_s snapshot.provider.integration_id ^ " activation="
  ^ (match snapshot.provider.activation with
     | Models_catalog.Auto -> "auto"
     | Enabled -> "enabled"
     | Disabled -> "disabled")
  ^ " package=" ^ Rrlog.esc snapshot.provider.package ^ " identity="
  ^ Rrlog.opt_s snapshot.provider.identity ^ " environment=["
  ^ Rrlog.list_s snapshot.environment ^ "] models=["
  ^ String.concat ","
      (List.map
         (fun (m : Models_catalog.model_info) -> Rrlog.esc m.id)
         snapshot.models)
  ^ "]"

let show_resolved r =
  "snapshot={" ^ show_snapshot r.snapshot ^ "} model={" ^ show_model r.model
  ^ "} variant="
  ^ (match r.variant with None -> "-" | Some v -> Rrlog.esc v.id)
  ^ " package=" ^ Rrlog.esc r.package ^ " route=" ^ route_to_string r.route
  ^ " base_url=" ^ Rrlog.esc r.base_url ^ " url=" ^ Rrlog.esc r.url
  ^ " auth=" ^ Provider_transport.show_auth r.auth ^ " auth_source="
  ^ show_auth_source r.auth_source ^ " credential_id="
  ^ Rrlog.opt_s r.credential_id ^ " settings=" ^ Rrlog.j_opt_s r.settings
  ^ " headers=[" ^ Rrlog.pairs_s r.headers ^ "] body_overlay="
  ^ Rrlog.j_opt_s r.body_overlay ^ " timeouts="
  ^ Provider_transport.show_timeouts r.timeouts

type config = {
  catalog : Models_catalog.catalog;
  credentials : Credential.store;
  getenv : string -> string option;
  tools : Provider_openai.tool list;
  request_kind : string;
  output_cap : int option;
  timeouts : Provider_transport.timeouts option;
  curl_path : string;
  parent_session_id : string option;
  fork_session_id : string option;
  on_event : Turn.event -> unit;
  identity_service : string option;
  attachment_paths :
    Message.t list -> Media_lowering.attachment_paths option;
}

let show_config config =
  "catalog=[" ^ String.concat ";" (List.map show_snapshot config.catalog)
  ^ "] credentials=["
  ^ String.concat ","
      (List.map
         (fun (e : Credential.entry) ->
           Rrlog.esc e.id ^ "@" ^ Rrlog.esc e.integration_id ^ ":"
           ^ Rrlog.bool_s e.active)
         config.credentials)
  ^ "] tools=[" ^ Provider_openai.tools_s config.tools
  ^ "] request_kind=" ^ Rrlog.esc config.request_kind ^ " output_cap="
  ^ Rrlog.int_opt_s config.output_cap ^ " timeouts="
  ^ (match config.timeouts with
     | None -> "-"
     | Some t -> Provider_transport.show_timeouts t)
  ^ " curl_path=" ^ Rrlog.esc config.curl_path ^ " parent="
  ^ Rrlog.opt_s config.parent_session_id ^ " fork="
  ^ Rrlog.opt_s config.fork_session_id ^ " identity_service="
  ^ Rrlog.opt_s config.identity_service

let show_content = function
  | Message.Text { text; native } ->
      "text:" ^ Rrlog.esc text ^ ":"
      ^ (match native with
         | None -> "-"
         | Some fields -> Rrlog.json_s (Message.Object fields))
  | Message.Reasoning { text; native } ->
      "reasoning:" ^ Rrlog.esc text ^ ":"
      ^ (match native with
         | None -> "-"
         | Some fields -> Rrlog.json_s (Message.Object fields))
  | Message.Compaction_part { provider; id; encrypted; text } ->
      "compaction_part:" ^ Rrlog.esc provider ^ ":" ^ Rrlog.opt_s id ^ ":"
      ^ Rrlog.opt_s encrypted ^ ":" ^ Rrlog.opt_s text
  | Message.Tool { id; name; executed; native; state } ->
      "tool:" ^ Rrlog.esc id ^ ":" ^ Rrlog.esc name ^ ":"
      ^ Rrlog.bool_opt_s executed ^ ":"
      ^ (match native with
         | None -> "-"
         | Some fields -> Rrlog.json_s (Message.Object fields))
      ^ ":" ^ Rrlog.esc state.status ^ ":" ^ Rrlog.json_s state.input

let show_message = function
  | Message.User { text } -> "user:" ^ Rrlog.esc text
  | Message.Assistant { agent; model; content } ->
      "assistant:agent=" ^ Rrlog.esc agent ^ " model="
      ^ Rrlog.esc model.providerID ^ "/" ^ Rrlog.esc model.id ^ " variant="
      ^ Rrlog.opt_s model.variant ^ " content=["
      ^ String.concat "," (List.map show_content content) ^ "]"
  | Message.System { text } -> "system:" ^ Rrlog.esc text
  | Message.Synthetic { text } -> "synthetic:" ^ Rrlog.esc text
  | Message.AgentSelected { agent } -> "agent_selected:" ^ Rrlog.esc agent
  | Message.ModelSelected { model } ->
      "model_selected:" ^ Rrlog.esc model.providerID ^ "/"
      ^ Rrlog.esc model.id ^ ":" ^ Rrlog.opt_s model.variant
  | Message.Idle { outcome } -> "idle:" ^ Rrlog.esc outcome
  | Message.Compaction { reason } -> "compaction:" ^ Rrlog.esc reason
  | Message.LocationSwitched { location } ->
      "location:" ^ Rrlog.esc location.directory ^ ":"
      ^ Rrlog.opt_s location.workspaceID
  | Message.Skill { skill; name; text } ->
      "skill:" ^ Rrlog.esc skill ^ ":" ^ Rrlog.esc name ^ ":"
      ^ Rrlog.esc text
  | Message.Shell { command; output; background } ->
      "shell:" ^ Rrlog.esc command ^ ":"
      ^ (match output with None -> "-" | Some o -> Rrlog.esc o.output)
      ^ ":" ^ Rrlog.bool_s background

let show_history history =
  String.concat "," (List.map show_message history)

let show_request (request : Session_runner.request) =
  "session_id=" ^ Rrlog.esc request.session_id ^ " agent="
  ^ Rrlog.esc request.agent.id ^ " agent_settings="
  ^ Rrlog.j_s request.agent.request.settings ^ " agent_headers=["
  ^ Rrlog.pairs_s request.agent.request.headers ^ "] agent_body="
  ^ Rrlog.j_s request.agent.request.body ^ " model="
  ^ Rrlog.esc request.model.providerID ^ "/" ^ Rrlog.esc request.model.id
  ^ " variant=" ^ Rrlog.opt_s request.model.variant ^ " step="
  ^ string_of_int request.step ^ " system=[" ^ Rrlog.list_s request.system
  ^ "] history=[" ^ show_history request.history ^ "]"

(* ---- pure helpers (real logic) ---- *)

let starts_with prefix value =
  String.length value >= String.length prefix
  && String.sub value 0 (String.length prefix) = prefix

let ends_with suffix value =
  String.length value >= String.length suffix
  && String.sub value
       (String.length value - String.length suffix)
       (String.length suffix)
     = suffix

let normalize_package package =
  let package = String.trim package in
  if starts_with "@opencode-ai/ai/" package then
    "@opencode/ai/"
    ^ String.sub package
        (String.length "@opencode-ai/ai/")
        (String.length package - String.length "@opencode-ai/ai/")
  else if package = "@opencode/ai/providers/openai-compatible-responses" then
    "@opencode/ai/providers/openai-compatible/responses"
  else package

let trim_trailing_slashes value =
  let rec go length =
    if length > 0 && value.[length - 1] = '/' then go (length - 1)
    else length
  in
  String.sub value 0 (go (String.length value))

let first_some values = List.find_map Fun.id values

let json_field name = function
  | Some json -> Json.find name json
  | None -> None

let json_string_field name json =
  Option.bind (json_field name json) Json.as_string

let json_bool_field name json =
  Option.bind (json_field name json) Json.as_bool

let json_int_field name json =
  Option.bind (json_field name json) Json.as_int

let json_float_field name json =
  Option.bind (json_field name json) Json.as_float

let merge_json_options values =
  List.fold_left Models_catalog.merge_overlay None values

let merge_header_options values =
  Option.value
    (List.fold_left Models_catalog.merge_headers None values)
    ~default:[]

let generation_string names settings body =
  List.find_map
    (fun name ->
      first_some
        [ json_string_field name body; json_string_field name settings ])
    names

let generation_int names settings body =
  List.find_map
    (fun name ->
      first_some [ json_int_field name body; json_int_field name settings ])
    names

let generation_float names settings body =
  List.find_map
    (fun name ->
      first_some
        [ json_float_field name body; json_float_field name settings ])
    names

let generation_stop settings body =
  let from json =
    match json_field "stop" json with
    | Some (Json.String value) -> Some [ value ]
    | Some (Json.Array values) ->
        let strings = List.filter_map Json.as_string values in
        if strings = [] then None else Some strings
    | _ -> (
        match json_field "stopSequences" json with
        | Some (Json.Array values) ->
            let strings = List.filter_map Json.as_string values in
            if strings = [] then None else Some strings
        | _ -> None)
  in
  first_some [ from body; from settings ]

let string_list_field name settings overlay =
  let from json =
    match json_field name json with
    | Some (Json.Array values) ->
        let strings = List.filter_map Json.as_string values in
        if strings = [] then None else Some strings
    | _ -> None
  in
  first_some [ from overlay; from settings ]

let metadata_pairs settings overlay =
  let from json =
    match json_field "metadata" json with
    | Some (Json.Object fields) ->
        let pairs =
          List.filter_map
            (fun (k, v) -> Option.map (fun v -> (k, v)) (Json.as_string v))
            fields
        in
        if pairs = [] then None else Some pairs
    | _ -> None
  in
  first_some [ from overlay; from settings ]

let message_json_of_json = Rrlog.message_of_json

let rec json_of_message_json = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String value -> Json.String value
  | Message.Array values ->
      Json.Array (List.map json_of_message_json values)
  | Message.Object fields ->
      Json.Object
        (List.map
           (fun (name, value) -> (name, json_of_message_json value))
           fields)

let native_json settings overlay keys =
  Message.Object
    (List.filter_map
       (fun name ->
         match
           first_some [ json_field name overlay; json_field name settings ]
         with
         | Some value -> Some (name, message_json_of_json value)
         | None -> None)
       keys)

let apply_body_overlay body overlay =
  match overlay with
  | None -> body
  | Some (Json.Object fields) ->
      let overlay =
        Json.Object
          (List.filter
             (fun (name, _) ->
               not
                 (List.mem name
                    [
                      "apiKey"; "authToken"; "accessToken"; "gatewayApiKey";
                      "baseURL"; "timeout"; "headerTimeout"; "chunkTimeout";
                      "maxTokens"; "maxOutputTokens"; "topP"; "topK";
                      "frequencyPenalty"; "presencePenalty";
                      "reasoningEffort"; "stopSequences";
                    ]))
             fields)
      in
      let merged =
        Models_catalog.merge_overlay
          (Some (json_of_message_json body))
          (Some overlay)
      in
      Option.value (Option.map message_json_of_json merged) ~default:body
  | Some _ -> body

let force_stream_and_model body model_id =
  match body with
  | Message.Object fields ->
      let fields =
        List.filter
          (fun (name, _) -> name <> "stream" && name <> "model")
          fields
      in
      Message.Object
        (("model", Message.String model_id)
        :: fields
        @ [ ("stream", Message.Bool true) ])
  | body -> body

let apply_output_cap ~cap = function
  | Some value -> (
      match cap with
      | Some cap -> Some (min cap value)
      | None -> Some value)
  | None -> cap

let integration_id (snapshot : Models_catalog.snapshot) =
  Option.value snapshot.provider.integration_id
    ~default:snapshot.provider.id

let package_of snapshot (model : Models_catalog.model_info) =
  match model.package with
  | Some package when String.trim package <> "" ->
      Some (normalize_package package)
  | _ ->
      let package = String.trim snapshot.Models_catalog.provider.package in
      if package = "" then None else Some (normalize_package package)

let make_provider_error ?code ?raw_message ?(retryable = false) ~type_
    ~message ?status ?retry_after_ms ?body ?http ?delivery () =
  Session_runner.provider_error ?code ?raw_message ~retryable ?body ?http
    ?delivery
    { Message.type_; message; status; retryAfterMs = retry_after_ms }

let no_route message =
  make_provider_error ~type_:"provider.no-route" ~message ()

let resolve_variant (model : Models_catalog.model_info) variant_id =
  match variant_id with
  | None | Some "default" -> Ok None
  | Some id -> (
      match
        List.find_opt
          (fun (variant : Models_catalog.variant) -> variant.id = id)
          model.variants
      with
      | Some variant -> Ok (Some variant)
      | None ->
          Error
            (no_route
               (Printf.sprintf "Variant unavailable for %s/%s: %s"
                  model.provider_id model.id id)))

let model_unavailable provider_id model_id =
  let message =
    if provider_id = "azure-cognitive-services" then
      Printf.sprintf
        "Model unavailable: %s/%s. This provider has been deprecated; use \
         azure/%s instead."
        provider_id model_id model_id
    else if provider_id = "google-vertex-anthropic" then
      Printf.sprintf
        "Model unavailable: %s/%s. This provider has been deprecated; use \
         google-vertex/%s instead."
        provider_id model_id model_id
    else Printf.sprintf "Model unavailable: %s/%s" provider_id model_id
  in
  no_route message

let cache_policy_of_settings settings =
  match json_field "cache" settings with
  | Some cache -> (
      match json_string_field "ttl" (Some cache) with
      | Some ttl ->
          Some
            (Ai_core.Cache_policy.Object
               { tools = None; system = None; messages = None; ttl = Some ttl })
      | None -> None)
  | None -> None

let cache_explicit_of_settings settings =
  match json_string_field "cacheFormat" settings with
  | Some "alibaba" -> Some Ai_core.Cache_policy.qwen
  | Some "anthropic" ->
      Some
        (Ai_core.Cache_policy.Explicit_targets
           {
             targets = [ "tools"; "system"; "messages" ];
             max_breakpoints = None;
           })
  | _ -> None

let cache_none_of settings =
  json_bool_field "cache" settings = Some false
  || json_string_field "cache" settings = Some "none"

let prompt_cache_affinity ~provider_id ~package ~settings =
  match json_bool_field "supportsPromptCacheKey" settings with
  | Some _ as value -> value
  | None ->
      if
        List.mem provider_id
          [
            "abliteration-ai"; "aihubmix"; "anyapi"; "auriko"; "edenai";
            "jalapeno"; "llama"; "morph"; "snowflake-cortex";
            "tencent-tokenhub"; "upstage"; "venice";
          ]
        || List.mem (normalize_package package)
             [
               "@opencode/ai/providers/openai/chat";
               "@opencode/ai/providers/azure/chat";
               "@opencode/ai/providers/cerebras";
               "@opencode/ai/providers/deepinfra";
               "@opencode/ai/providers/digitalocean/chat";
               "@opencode/ai/providers/fireworks";
               "@opencode/ai/providers/meta/chat";
               "@opencode/ai/providers/moonshot/chat";
               "@opencode/ai/providers/openrouter";
               "@opencode/ai/providers/venice";
             ]
      then Some true
      else None

let prompt_cache_key affinity =
  let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') in
  let affinity =
    if
      String.length affinity = 68
      && String.sub affinity 0 4 = "ses_"
      && String.for_all is_hex (String.sub affinity 4 64)
    then String.sub affinity 4 64
    else affinity
  in
  let rec clamp index count =
    if index >= String.length affinity || count = 64 then index
    else
      let byte = Char.code affinity.[index] in
      if byte land 0xC0 = 0x80 then clamp (index + 1) count
      else clamp (index + 1) (count + 1)
  in
  let length = clamp 0 0 in
  let rec extend index =
    if
      index < String.length affinity
      && Char.code affinity.[index] land 0xC0 = 0x80
    then extend (index + 1)
    else index
  in
  String.sub affinity 0 (extend length)

let affinity_of config (request : Session_runner.request) =
  match config.parent_session_id with
  | Some parent -> parent
  | None -> (
      match config.fork_session_id with
      | Some fork -> fork
      | None -> request.session_id)

let request_affinity config request =
  Rrlog.logf "call.rp.request_affinity session_id=%s"
    (Rrlog.esc request.Session_runner.session_id);
  affinity_of config request

let chat_prompt_cache_key config request ~provider_id ~package ~settings =
  Rrlog.logf "call.rp.chat_prompt_cache_key provider_id=%s package=%s \
             settings=%s"
    (Rrlog.esc provider_id) (Rrlog.esc package) (Rrlog.j_opt_s settings);
  if
    prompt_cache_affinity ~provider_id ~package ~settings = Some true
    && not (cache_none_of settings)
  then Some (prompt_cache_key (affinity_of config request))
  else None

let responses_prompt_cache_key config request ~provider_id ~package
    ~settings =
  Rrlog.logf
    "call.rp.responses_prompt_cache_key provider_id=%s package=%s settings=%s"
    (Rrlog.esc provider_id) (Rrlog.esc package) (Rrlog.j_opt_s settings);
  if
    prompt_cache_affinity ~provider_id ~package ~settings = Some false
    || cache_none_of settings
  then None
  else Some (prompt_cache_key (affinity_of config request))

let substitute_variables config ~provider_id ~model_id settings base_url =
  Rrlog.logf
    "call.rp.substitute_variables provider_id=%s model_id=%s settings=%s \
     base_url=%s"
    (Rrlog.esc provider_id) (Rrlog.esc model_id) (Rrlog.j_opt_s settings)
    (Rrlog.esc base_url);
  let missing = ref [] in
  let buf = Buffer.create (String.length base_url) in
  let rec go index =
    if index < String.length base_url then
      if
        index + 1 < String.length base_url
        && base_url.[index] = '$'
        && base_url.[index + 1] = '{'
      then
        match String.index_from_opt base_url (index + 2) '}' with
        | Some close ->
            let name =
              String.sub base_url (index + 2) (close - index - 2)
            in
            let value =
              if name = "AWS_REGION" then
                match json_string_field "region" settings with
                | Some _ as value -> value
                | None -> config.getenv name
              else config.getenv name
            in
            (match value with
             | Some value -> Buffer.add_string buf value
             | None ->
                 if not (List.mem name !missing) then
                   missing := !missing @ [ name ];
                 Buffer.add_string buf
                   (String.sub base_url index (close - index + 1)));
            go (close + 1)
        | None ->
            Buffer.add_char buf base_url.[index];
            go (index + 1)
      else begin
        Buffer.add_char buf base_url.[index];
        go (index + 1)
      end
  in
  go 0;
  match !missing with
  | [] -> Ok (Buffer.contents buf)
  | variables ->
      Error
        (no_route
           (Printf.sprintf
              "Cannot initialize %s/%s: %s %s required to resolve the \
               provider endpoint"
              provider_id model_id
              (String.concat ", " variables)
              (if List.length variables = 1 then "is" else "are")))

let timeout_setting settings name =
  match json_field name settings with
  | Some (Json.Bool false) -> Some None
  | Some value -> (
      match Json.as_float value with
      | Some ms when ms > 0. && Float.is_finite ms ->
          Some (Some (max 1 (int_of_float ms)))
      | _ -> None)
  | None -> None

let timeouts_of config settings (model : Models_catalog.model_info) =
  Rrlog.logf "call.rp.timeouts_of settings=%s model=%s"
    (Rrlog.j_opt_s settings) (show_model model);
  match config.timeouts with
  | Some timeouts -> timeouts
  | None ->
      let family = Option.value model.family ~default:"" in
      let long_header =
        starts_with "gemini" family || starts_with "deepseek" family
      in
      {
        Provider_transport.total_ms =
          Option.value (timeout_setting settings "timeout") ~default:None;
        headers_ms =
          Option.value
            (timeout_setting settings "headerTimeout")
            ~default:(Some (if long_header then 600_000 else 300_000));
        chunk_ms =
          Option.value
            (timeout_setting settings "chunkTimeout")
            ~default:(Some 900_000);
      }

(* ---- scripted faces ---- *)

let find_in_catalog catalog provider_id model_id =
  List.find_map
    (fun (snapshot : Models_catalog.snapshot) ->
      if snapshot.provider.id <> provider_id then None
      else
        Option.map
          (fun model -> (snapshot, model))
          (List.find_opt
             (fun (model : Models_catalog.model_info) -> model.id = model_id)
             snapshot.models))
    catalog

let find_available catalog provider_id model_id =
  Rrlog.logf "call.rp.find_available provider_id=%s model_id=%s catalog=%d"
    (Rrlog.esc provider_id) (Rrlog.esc model_id) (List.length catalog);
  find_in_catalog catalog provider_id model_id

(* Scripted select_model: queue "select" item
   "ok:<provider>/<model>|<variant or ->" / "err:<type>|<msg>";
   default: the request model if in catalog, else first
   catalog entry, variant from the request. *)
let select_model config (request : Session_runner.request) =
  Rrlog.logf "call.rp.select_model request={%s}" (show_request request);
  match Rrlog.pop "select" with
  | Some item when Rrlog.starts_with "err:" item ->
      let rest = Rrlog.drop_prefix "err:" item in
      Error
        (make_provider_error ~type_:(Rrlog.field rest 0)
           ~message:(Rrlog.field rest 1) ())
  | Some item when Rrlog.starts_with "ok:" item ->
      let rest = Rrlog.drop_prefix "ok:" item in
      let target = Rrlog.field rest 0 in
      let variant = Rrlog.field rest 1 in
      (match String.index_opt target '/' with
       | Some i ->
           let provider_id = String.sub target 0 i in
           let model_id =
             String.sub target (i + 1) (String.length target - i - 1)
           in
           (match find_in_catalog config.catalog provider_id model_id with
            | Some (snapshot, model) ->
                Ok
                  ( snapshot,
                    model,
                    if variant = "" || variant = "-" then None
                    else Some variant )
            | None ->
                Error (model_unavailable provider_id model_id))
       | None -> Error (no_route "scripted select target"))
  | _ -> (
      match
        find_in_catalog config.catalog request.model.providerID
          request.model.id
      with
      | Some (snapshot, model) -> Ok (snapshot, model, request.model.variant)
      | None -> (
          match config.catalog with
          | snapshot :: _ -> (
              match snapshot.models with
              | model :: _ -> Ok (snapshot, model, request.model.variant)
              | [] -> Error (no_route "empty catalog"))
          | [] -> Error (no_route "empty catalog")))

(* Scripted identity_apply: queue "identity" item "ok" /
   "override" / "override:<identity>" /
   "headers:<k=v,...>" / "err:<message>"; default ok. *)
let identity_apply config snapshot headers =
  Rrlog.logf
    "call.rp.identity_apply identity_service=%s snapshot={%s} headers=[%s]"
    (Rrlog.opt_s config.identity_service) (show_snapshot snapshot)
    (Rrlog.pairs_s headers);
  match Rrlog.pop_or "identity" "ok" with
  | item when Rrlog.starts_with "err:" item ->
      Error
        (make_provider_error ~type_:"provider.auth"
           ~message:(Rrlog.drop_prefix "err:" item) ())
  | item when Rrlog.starts_with "headers:" item ->
      Ok
        ( Provider_transport.parse_pairs
            (Rrlog.drop_prefix "headers:" item),
          None )
  | item when Rrlog.starts_with "override" item ->
      let identity =
        if Rrlog.starts_with "override:" item then
          Rrlog.drop_prefix "override:" item
        else
          Option.value snapshot.provider.identity ~default:"identity"
      in
      Ok
        ( headers,
          Some
            ( Provider_transport.No_auth,
              Identity_token identity,
              None ) )
  | _ -> Ok (headers, None)

(* Scripted resolved_credential_value: queue "cred_value"
   item "ok" (entry value) / "key:<k>" / "oauth:<t>" /
   "external" / "err:<type>|<message>". *)
let resolved_credential_value config (entry : Credential.entry) =
  Rrlog.logf "call.rp.resolved_credential_value entry=%s integration=%s"
    (Rrlog.esc entry.id) (Rrlog.esc entry.integration_id);
  ignore config;
  match Rrlog.pop_or "cred_value" "ok" with
  | item when Rrlog.starts_with "err:" item ->
      let rest = Rrlog.drop_prefix "err:" item in
      Error
        (make_provider_error ~type_:(Rrlog.field rest 0)
           ~message:(Rrlog.field rest 1) ())
  | item when Rrlog.starts_with "key:" item ->
      Ok
        (Credential.Key
           { key = Rrlog.drop_prefix "key:" item; metadata = None })
  | item when Rrlog.starts_with "oauth:" item ->
      Ok (Credential.OAuth { access = Rrlog.drop_prefix "oauth:" item })
  | "external" -> Ok (Credential.External "external")
  | _ -> Ok entry.value

(* Scripted session_error_of: queue "session_error" item
   "<type>|<message>"; default provider.<problem>. *)
let session_error_of ~problem ~message ~body ~status ~code ~http =
  Rrlog.logf
    "call.rp.session_error_of problem=%s message=%s body=%s status=%s \
     code=%s http=%s"
    (Rrlog.esc problem) (Rrlog.esc message) (Rrlog.opt_s body)
    (Rrlog.int_opt_s status) (Rrlog.opt_s code)
    (Provider_error.show_http http);
  match Rrlog.pop "session_error" with
  | Some item -> (Rrlog.field item 0, Rrlog.field item 1)
  | None ->
      let type_ =
        if starts_with "provider." problem then problem
        else "provider." ^ problem
      in
      (type_, message)

let error_of_transport_gen queue provider_id
    (error : Provider_transport.error) =
  Rrlog.logf "call.rp.%s provider_id=%s error={%s}" queue
    (Rrlog.opt_s provider_id) (Provider_transport.show_error error);
  match Rrlog.pop queue with
  | Some item ->
      make_provider_error ~type_:(Rrlog.field item 0)
        ~message:(Rrlog.field item 1)
        ~retryable:(Rrlog.field item 2 = "1")
        ?code:error.code ?body:error.body ?http:error.http
        ?status:error.status ?retry_after_ms:error.retry_after_ms
        ~raw_message:error.message ()
  | None ->
      make_provider_error
        ~type_:
          (if starts_with "provider." error.problem then error.problem
           else "provider." ^ error.problem)
        ~message:error.message ~retryable:error.retryable ?code:error.code
        ?body:error.body ?http:error.http ?status:error.status
        ?retry_after_ms:error.retry_after_ms ~raw_message:error.message ()

let error_of_transport error =
  error_of_transport_gen "error_of_transport" None error

let error_of_transport_for provider_id error =
  error_of_transport_gen "error_of_transport_for" (Some provider_id) error

let fitted_output_limit ~kind ~tools (model : Models_catalog.model_info)
    (request : Session_runner.request) =
  Rrlog.logf "call.rp.fitted_output_limit kind=%s tools=[%s] model=%s \
             session_id=%s"
    (Rrlog.esc kind) (Provider_openai.tools_s tools) (show_model model)
    (Rrlog.esc request.session_id);
  Rrlog.int_of_string_default 4096 (Rrlog.pop_or "fitted" "4096")

let user_text (message : Message.t) =
  Rrlog.logf "call.rp.user_text message=%s" (show_message message);
  match message with
  | Message.User { text } -> text
  | Message.Synthetic { text } -> text
  | _ -> ""

(* Scripted user_parts: queue "user_parts" item "none"
   (default) / "parts:<text1>;<text2>" /
   "media:<media_type>|<data>|<filename or ->". *)
let user_parts ?paths (message : Message.t) =
  Rrlog.logf "call.rp.user_parts paths=%s message=%s"
    (Media_lowering.show_paths paths) (show_message message);
  match Rrlog.pop_or "user_parts" "none" with
  | item when Rrlog.starts_with "parts:" item ->
      let rest = Rrlog.drop_prefix "parts:" item in
      Some
        (List.map
           (fun text -> Ai_core.Content_part.Text text)
           (if rest = "" then [] else String.split_on_char ';' rest))
  | item when Rrlog.starts_with "media:" item ->
      let rest = Rrlog.drop_prefix "media:" item in
      Some
        [
          Ai_core.Content_part.Media
            {
              asset =
                {
                  Ai_core.Media.media_type = Rrlog.field rest 0;
                  data = Rrlog.field rest 1;
                };
              filename =
                (let name = Rrlog.field rest 2 in
                 if name = "" || name = "-" then None else Some name);
              native = None;
            };
        ]
  | _ -> None

let tool_input_of_state (state : Message.tool_state) =
  Rrlog.logf "call.rp.tool_input_of_state status=%s input=%s"
    (Rrlog.esc state.status) (Rrlog.json_s state.input);
  state.input

(* Scripted tool_result_of_content: derived from the tool
   state; queue "tool_result_parts" item "parts:<text>" adds
   media parts, "none" (default) none. *)
let tool_result_of_content = function
  | Message.Tool { id; state; _ }
    when state.status = "completed" || state.status = "error" ->
      Rrlog.logf "call.rp.tool_result_of_content id=%s status=%s"
        (Rrlog.esc id) (Rrlog.esc state.status);
      let text =
        match state.input with
        | Message.String text -> text
        | other -> Rrlog.json_s other
      in
      let parts =
        match Rrlog.pop_or "tool_result_parts" "none" with
        | item when Rrlog.starts_with "parts:" item ->
            Some
              [
                Ai_core.Content_part.Text
                  (Rrlog.drop_prefix "parts:" item);
              ]
        | item when Rrlog.starts_with "media:" item ->
            let rest = Rrlog.drop_prefix "media:" item in
            Some
              [
                Ai_core.Content_part.Media
                  {
                    asset =
                      {
                        Ai_core.Media.media_type = Rrlog.field rest 0;
                        data = Rrlog.field rest 1;
                      };
                    filename =
                      (let name = Rrlog.field rest 2 in
                       if name = "" || name = "-" then None else Some name);
                    native = None;
                  };
              ]
        | _ -> None
      in
      Some (id, text, state.status = "error", parts)
  | content ->
      Rrlog.logf "call.rp.tool_result_of_content other=%s"
        (show_content content);
      None

(* Derived assistant_parts; queue "assistant_parts" item
   "parts:<text>|<reasoning or ->|<signature or ->" overrides
   text/reasoning/signature with no calls/results. *)
let assistant_parts content =
  Rrlog.logf "call.rp.assistant_parts content=[%s]"
    (String.concat "," (List.map show_content content));
  match Rrlog.pop "assistant_parts" with
  | Some item when Rrlog.starts_with "parts:" item ->
      let rest = Rrlog.drop_prefix "parts:" item in
      let opt value =
        if value = "" || value = "-" then None else Some value
      in
      ( Rrlog.field rest 0,
        opt (Rrlog.field rest 1),
        opt (Rrlog.field rest 2),
        [],
        [] )
  | _ ->
      let text =
        List.filter_map
          (function Message.Text { text; _ } -> Some text | _ -> None)
          content
        |> String.concat ""
      in
      let reasoning_parts =
        List.filter_map
          (function
            | Message.Reasoning { text; native } -> Some (text, native)
            | _ -> None)
          content
      in
      let reasoning =
        match reasoning_parts with
        | [] -> None
        | parts -> Some (String.concat "" (List.map fst parts))
      in
      let signature =
        List.find_map
          (fun (_, native) ->
            match native with
            | Some fields -> (
                match List.assoc_opt "signature" fields with
                | Some (Message.String value) -> Some value
                | _ -> None)
            | None -> None)
          reasoning_parts
      in
      let calls =
        List.filter_map
          (function
            | Message.Tool { id; name; native; state; _ }
              when state.status <> "completed" && state.status <> "error" ->
                Some
                  {
                    Provider_openai.id;
                    name;
                    input = state.input;
                    native;
                  }
            | _ -> None)
          content
      in
      let results =
        List.filter_map
          (function
            | Message.Tool { id; state; _ }
              when state.status = "completed" || state.status = "error" ->
                let text =
                  match state.input with
                  | Message.String text -> text
                  | other -> Rrlog.json_s other
                in
                Some (id, text, state.status = "error", None)
            | _ -> None)
          content
      in
      (text, reasoning, signature, calls, results)

let reject_compaction ~route content =
  Rrlog.logf "call.rp.reject_compaction route=%s content=[%s]"
    (Rrlog.esc route)
    (String.concat "," (List.map show_content content));
  if
    List.exists
      (function Message.Compaction_part _ -> true | _ -> false)
      content
  then
    failwith
      (Printf.sprintf
         "%s assistant messages only support text, reasoning, and \
          tool-call content for now"
         route)

let hosted_items (request : Session_runner.request) =
  Rrlog.logf "call.rp.hosted_items session_id=%s history=[%s]"
    (Rrlog.esc request.session_id) (show_history request.history);
  match Rrlog.pop "hosted_items" with
  | Some item -> (
      match Rrlog.parse_message_json item with
      | Some (Message.Array items) -> items
      | Some other -> [ other ]
      | None -> [])
  | None -> []

let openai_messages ?paths ?(exclude_result_ids = [])
    ?(keep_effort_markers = false) ?(async_enabled = false)
    (request : Session_runner.request) =
  Rrlog.logf
    "call.rp.openai_messages paths=%s exclude=[%s] keep=%s async=%s \
     request={%s}"
    (Media_lowering.show_paths paths) (Rrlog.list_s exclude_result_ids)
    (Rrlog.bool_s keep_effort_markers) (Rrlog.bool_s async_enabled)
    (show_request request);
  match Rrlog.pop "openai_messages" with
  | Some "empty" -> []
  | Some item when Rrlog.starts_with "user:" item ->
      [ Provider_openai.User (Rrlog.drop_prefix "user:" item) ]
  | _ ->
      List.filter_map
        (function
          | Message.User { text } ->
              if text = "" then None else Some (Provider_openai.User text)
          | Message.Synthetic { text } -> Some (Provider_openai.User text)
          | Message.System { text } ->
              Some (Provider_openai.System_update text)
          | Message.Assistant { content; _ } ->
              let text, reasoning, _signature, calls, _results =
                assistant_parts content
              in
              Some
                (Provider_openai.Assistant { text; reasoning; tool_calls = calls })
          | _ -> None)
        request.history

let anthropic_messages ?paths ?(keep_effort_markers = false) ?metadata_key
    (request : Session_runner.request) =
  Rrlog.logf
    "call.rp.anthropic_messages paths=%s keep=%s metadata_key=%s request={%s}"
    (Media_lowering.show_paths paths) (Rrlog.bool_s keep_effort_markers)
    (Rrlog.opt_s metadata_key) (show_request request);
  match Rrlog.pop "anthropic_messages" with
  | Some "empty" -> []
  | Some item when Rrlog.starts_with "user:" item ->
      [
        {
          Provider_anthropic.role = "user";
          text = Rrlog.drop_prefix "user:" item;
        };
      ]
  | _ ->
      List.filter_map
        (function
          | Message.User { text } ->
              if text = "" then None
              else Some { Provider_anthropic.role = "user"; text }
          | Message.Synthetic { text } ->
              Some { Provider_anthropic.role = "user"; text }
          | Message.Assistant { content; _ } ->
              let text, _reasoning, _signature, _calls, _results =
                assistant_parts content
              in
              Some { Provider_anthropic.role = "assistant"; text }
          | _ -> None)
        request.history

let anthropic_system (request : Session_runner.request) =
  Rrlog.logf "call.rp.anthropic_system system=[%s]"
    (Rrlog.list_s request.system);
  List.filter (fun text -> text <> "") request.system

let mistral_messages ?paths (request : Session_runner.request) =
  Rrlog.logf "call.rp.mistral_messages paths=%s request={%s}"
    (Media_lowering.show_paths paths) (show_request request);
  match Rrlog.pop "mistral_messages" with
  | Some "empty" -> []
  | Some item when Rrlog.starts_with "user:" item ->
      [
        {
          Provider_mistral.role = "user";
          text = Rrlog.drop_prefix "user:" item;
        };
      ]
  | _ ->
      List.filter_map
        (function
          | Message.User { text } ->
              if text = "" then None
              else Some { Provider_mistral.role = "user"; text }
          | Message.Synthetic { text } ->
              Some { Provider_mistral.role = "user"; text }
          | Message.Assistant { content; _ } ->
              let text, _reasoning, _signature, _calls, _results =
                assistant_parts content
              in
              Some { Provider_mistral.role = "assistant"; text }
          | _ -> None)
        request.history

let optimize_system config (request : Session_runner.request)
    (model : Models_catalog.model_info) =
  Rrlog.logf "call.rp.optimize_system model=%s request={%s}"
    (show_model model) (show_request request);
  ignore config;
  match Rrlog.pop "optimize" with
  | Some item when Rrlog.starts_with "system:" item ->
      let rest = Rrlog.drop_prefix "system:" item in
      {
        request with
        Session_runner.system =
          (if rest = "" then [] else String.split_on_char ';' rest);
      }
  | _ -> request

let session_headers config (request : Session_runner.request) =
  Rrlog.logf "call.rp.session_headers parent=%s fork=%s session_id=%s"
    (Rrlog.opt_s config.parent_session_id)
    (Rrlog.opt_s config.fork_session_id)
    (Rrlog.esc request.session_id);
  match Rrlog.pop "session_headers" with
  | Some item -> Provider_transport.parse_pairs item
  | None -> [ ("x-session-id", request.session_id) ]

(* Scripted gateway_header_move: queue "gateway" item
   "headers:<pairs>" and/or "auth:none|bearer:<t>|api_key:<h>|<p>|<k>"
   separated by ';'. Default identity. *)
let gateway_header_move config snapshot ~package ~settings ~headers ~auth =
  Rrlog.logf
    "call.rp.gateway_header_move snapshot={%s} package=%s settings=%s \
     headers=[%s] auth=%s"
    (show_snapshot snapshot) (Rrlog.esc package) (Rrlog.j_opt_s settings)
    (Rrlog.pairs_s headers) (Provider_transport.show_auth auth);
  ignore config;
  match Rrlog.pop "gateway" with
  | None -> (headers, auth)
  | Some item ->
      List.fold_left
        (fun (headers, auth) part ->
          if Rrlog.starts_with "headers:" part then
            ( Provider_transport.parse_pairs
                (Rrlog.drop_prefix "headers:" part),
              auth )
          else if Rrlog.starts_with "auth:" part then
            let spec = Rrlog.drop_prefix "auth:" part in
            let auth =
              if spec = "none" then Provider_transport.No_auth
              else if Rrlog.starts_with "bearer:" spec then
                Provider_transport.Bearer (Rrlog.drop_prefix "bearer:" spec)
              else if Rrlog.starts_with "api_key:" spec then
                let rest = Rrlog.drop_prefix "api_key:" spec in
                Provider_transport.Api_key
                  {
                    header = Rrlog.field rest 0;
                    prefix = Rrlog.field rest 1;
                    key = Rrlog.field rest 2;
                  }
              else auth
            in
            (headers, auth)
          else (headers, auth))
        (headers, auth)
        (String.split_on_char ';' item)

let encoding_of config settings ~provider_id ~base_url =
  Rrlog.logf "call.rp.encoding_of settings=%s provider_id=%s base_url=%s"
    (Rrlog.j_opt_s settings) (Rrlog.esc provider_id) (Rrlog.esc base_url);
  ignore config;
  match Rrlog.pop_or "encoding" "-" with
  | "-" -> None
  | name -> Ai_core.Request_encoding.of_string name

let mark_async_responses_body ?(tools = []) ~settings ~history body =
  Rrlog.logf "call.rp.mark_async tools=[%s] settings=%s history_len=%d \
             body=%s"
    (Provider_openai.tools_s tools) (Rrlog.j_opt_s settings)
    (List.length history) (Rrlog.json_s body);
  match Rrlog.pop "mark_async" with
  | Some item -> (
      match Rrlog.parse_message_json item with
      | Some marked -> marked
      | None -> body)
  | None -> body

let route_of_package package =
  Rrlog.logf "call.rp.route_of_package package=%s" (Rrlog.esc package);
  match Rrlog.pop "legacy_route" with
  | Some "openai_chat" -> Some Openai_chat
  | Some "anthropic_messages" -> Some Anthropic_messages
  | Some "mistral_chat" -> Some Mistral_chat
  | Some "cohere_chat" -> Some Cohere_chat
  | Some "alibaba_chat" -> Some Alibaba_chat
  | Some "alibaba_messages" -> Some Alibaba_messages
  | Some _ -> None
  | None -> None

let make_legacy_resolved config (request : Session_runner.request) =
  match
    find_in_catalog config.catalog request.model.providerID request.model.id
  with
  | Some (snapshot, model) ->
      {
        snapshot;
        model;
        variant = None;
        package =
          Option.value (package_of snapshot model) ~default:"legacy";
        route = Openai_chat;
        base_url = "https://legacy.example/v1";
        url = "https://legacy.example/v1/chat/completions";
        auth = Provider_transport.No_auth;
        auth_source = Keyless;
        credential_id = None;
        settings = None;
        headers = [];
        body_overlay = None;
        timeouts = Provider_transport.default_timeouts;
      }
  | None ->
      let snapshot =
        {
          Models_catalog.provider =
            {
              id = request.model.providerID;
              integration_id = None;
              activation = Models_catalog.Auto;
              package = "legacy";
              settings = None;
              headers = None;
              body = None;
              identity = None;
            };
          models = [];
          environment = [];
        }
      in
      let model =
        {
          Models_catalog.id = request.model.id;
          model_id = request.model.id;
          provider_id = request.model.providerID;
          family = None;
          package = None;
          settings = None;
          headers = None;
          body = None;
          capabilities =
            {
              tools = true;
              input = [ "text" ];
              temperature = None;
              reasoning_updates = None;
              reasoning_block_binding = None;
              tools_async = None;
              tools_freeform = None;
              tools_updates = [];
              system_updates = None;
            };
          variants = [];
        }
      in
      {
        snapshot;
        model;
        variant = None;
        package = "legacy";
        route = Openai_chat;
        base_url = "https://legacy.example/v1";
        url = "https://legacy.example/v1/chat/completions";
        auth = Provider_transport.No_auth;
        auth_source = Keyless;
        credential_id = None;
        settings = None;
        headers = [];
        body_overlay = None;
        timeouts = Provider_transport.default_timeouts;
      }

(* Scripted legacy prepare: queue "prepare" item "ok" /
   "err:<type>|<message>"; default ok. *)
let prepare config request =
  Rrlog.logf "call.rp.prepare config={%s} request={%s}" (show_config config)
    (show_request request);
  match Rrlog.pop_or "prepare" "ok" with
  | item when Rrlog.starts_with "err:" item ->
      let rest = Rrlog.drop_prefix "err:" item in
      Error
        (make_provider_error ~type_:(Rrlog.field rest 0)
           ~message:(Rrlog.field rest 1) ())
  | _ ->
      let resolved = make_legacy_resolved config request in
      let transport_request =
        Provider_transport.make_request ~url:resolved.url
          ~body:"{\"legacy\":true}" ~headers:resolved.headers
          ~auth:resolved.auth ~timeouts:resolved.timeouts
          ~curl_path:config.curl_path ()
      in
      Ok (resolved, transport_request)

(* Scripted legacy stream: queue "stream" items "ev:<tokens>"
   / "err:<type>|<message>|<retryable>" / "ok". *)
let stream ?on_event ?(include_raw = false) ~prepared config request =
  let resolved, transport_request = prepared in
  Rrlog.logf
    "call.rp.stream include_raw=%s on_event=%s resolved={%s} \
     transport={%s} request={%s}"
    (Rrlog.bool_s include_raw)
    (match on_event with Some _ -> "1" | None -> "0")
    (show_resolved resolved)
    (Provider_transport.show_request transport_request)
    (show_request request);
  let events = ref [] in
  let emit event =
    events := event :: !events;
    config.on_event event;
    Option.iter (fun callback -> callback event) on_event
  in
  let rec go () =
    match Rrlog.pop "stream" with
    | None -> Ok (List.rev !events)
    | Some "ok" -> Ok (List.rev !events)
    | Some item when Rrlog.starts_with "err:" item ->
        let rest = Rrlog.drop_prefix "err:" item in
        Error
          (make_provider_error ~type_:(Rrlog.field rest 0)
             ~message:(Rrlog.field rest 1)
             ~retryable:(Rrlog.field rest 2 = "1")
             ())
    | Some item when Rrlog.starts_with "ev:" item ->
        List.iter emit (Turn.of_tokens (Rrlog.drop_prefix "ev:" item));
        go ()
    | Some _ -> go ()
  in
  go ()
