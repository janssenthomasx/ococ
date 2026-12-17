(* AISDKNative, aligned with opencode packages/core/src/aisdk-native.ts.

   Pure-function port of the whole module: the aisdk: prefix helpers,
   mergeOverlay/mergeHeaders, the package/host replacement tables,
   native(), rewrite() (AI SDK package specifier -> native
   @opencode/ai package, with Bedrock/OpenRouter settings translated
   into settings/headers/body overlays), sdkSettings and
   nativeOptions().

   The original mutates its target in place; here [rewrite] returns a
   new target and returns the input unchanged when the specifier is
   absent or has no native replacement. Provider/model settings and
   body are [Json.t] objects (the shape Models_catalog carries),
   headers are string pairs, and a variant is exactly the
   { id, settings?, headers?, body? } the original Target type
   allows. [None] is JS [undefined] throughout; JSON has no
   undefined, so a key present with [Json.Null] is a real value. *)

let aisdk_prefix = "aisdk:"

let sap_ai_core_packages =
  [ "@jerome-benoit/sap-ai-provider-v2"; "@jerome-benoit/sap-ai-provider" ]

let is_aisdk = function
  | Some value -> String.starts_with ~prefix:aisdk_prefix value
  | None -> false

let aisdk value =
  if is_aisdk (Some value) then value else aisdk_prefix ^ value

(* Native provider entrypoints can persist in user configuration
   across the npm scope migration. *)
let package_name = function
  | Some value when String.starts_with ~prefix:"@opencode-ai/ai/" value ->
      Some
        ("@opencode/"
        ^ String.sub value
            (String.length "@opencode-ai/")
            (String.length value - String.length "@opencode-ai/"))
  | Some value when is_aisdk (Some value) ->
      Some
        (String.sub value (String.length aisdk_prefix)
           (String.length value - String.length aisdk_prefix))
  | value -> value

(* --- record helpers (JS object semantics over assoc lists) --- *)

(* Object.fromEntries: a repeated key keeps its first position and
   takes the last value. *)
let dedupe fields =
  List.fold_left
    (fun acc (key, value) ->
      if List.mem_assoc key acc then
        List.map
          (fun (other, existing) ->
            if other = key then (other, value) else (other, existing))
          acc
      else acc @ [ (key, value) ])
    [] fields

let fields_of = function Json.Object fields -> dedupe fields | _ -> []

let set_field fields key value =
  if List.mem_assoc key fields then
    List.map
      (fun (other, existing) ->
        if other = key then (other, value) else (other, existing))
      fields
  else fields @ [ (key, value) ]

let omit_fields fields keys =
  List.filter (fun (key, _) -> not (List.mem key keys)) fields

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let contains haystack needle =
  let length = String.length needle in
  let rec search index =
    index + length <= String.length haystack
    && (String.sub haystack index length = needle || search (index + 1))
  in
  length = 0 || search 0

(* --- mergeOverlay / mergeHeaders --- *)

(* Records merge recursively, overlay wins; key order is base keys
   first, then overlay-only keys (mergeRecord). A non-object side is
   not a record the original could be handed; it counts as absent
   only through [None], anything else is replaced wholesale. *)
let rec merge_record base overlay =
  let keys =
    List.map fst base
    @ List.filter_map
        (fun (key, _) ->
          if List.mem_assoc key base then None else Some key)
        overlay
  in
  List.map
    (fun key ->
      match (List.assoc_opt key base, List.assoc_opt key overlay) with
      | Some left, Some (Json.Object right) -> (
          match left with
          | Json.Object left ->
              (key, Json.Object (merge_record (dedupe left) (dedupe right)))
          | _ -> (key, Json.Object right))
      | _, Some right -> (key, right)
      | Some left, None -> (key, left)
      | None, None -> assert false)
    keys

let merge_overlay base overlay =
  match (base, overlay) with
  | None, value | value, None -> value
  | Some (Json.Object base), Some (Json.Object overlay) ->
      Some (Json.Object (merge_record (dedupe base) (dedupe overlay)))
  | Some _, Some overlay -> Some overlay

(* Case-insensitive keys, overlay wins; the surviving entry keeps the
   position of its first occurrence and the casing/value of its last
   (the original's Map keyed by lowercased name). *)
let merge_headers base overlay =
  match (base, overlay) with
  | None, value | value, None -> value
  | Some base, Some overlay ->
      let merged =
        List.fold_left
          (fun acc (key, value) ->
            let lower = String.lowercase_ascii key in
            if
              List.exists
                (fun (other, _) -> String.lowercase_ascii other = lower)
                acc
            then
              List.map
                (fun (other, existing) ->
                  if String.lowercase_ascii other = lower then (key, value)
                  else (other, existing))
                acc
            else acc @ [ (key, value) ])
          [] (base @ overlay)
      in
      Some merged

(* --- target / context shapes --- *)

type shape = Responses | Completions

type context = {
  provider_id : string;
  canonical : string option;
  model_id : string option;
  shape : shape option;
}

type variant = {
  id : string;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
}

type target = {
  package : string option;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  variants : variant list option;
}

type rewrite_input = {
  context : context;
  specifier : string option;
  builtins : string list;
}

(* --- replacement tables --- *)

let packages =
  [
    ("@ai-sdk/amazon-bedrock", "@opencode/ai/providers/amazon-bedrock");
    ("@ai-sdk/alibaba", "@opencode/ai/providers/alibaba/chat");
    ("@ai-sdk/anthropic", "@opencode/ai/providers/anthropic");
    ("@ai-sdk/azure", "@opencode/ai/providers/azure/responses");
    ("@ai-sdk/cerebras", "@opencode/ai/providers/cerebras");
    ("@ai-sdk/cohere", "@opencode/ai/providers/cohere");
    ("@ai-sdk/deepinfra", "@opencode/ai/providers/deepinfra");
    ("@ai-sdk/google", "@opencode/ai/providers/google");
    ("@ai-sdk/google-vertex", "@opencode/ai/providers/google-vertex");
    ( "@ai-sdk/google-vertex/anthropic",
      "@opencode/ai/providers/google-vertex/messages" );
    ("@ai-sdk/groq", "@opencode/ai/providers/groq");
    ("@ai-sdk/mistral", "@opencode/ai/providers/mistral");
    ("@ai-sdk/openai", "@opencode/ai/providers/openai");
    ("@ai-sdk/openai-compatible", "@opencode/ai/providers/openai-compatible");
    ("@ai-sdk/togetherai", "@opencode/ai/providers/togetherai");
    ("@ai-sdk/xai", "@opencode/ai/providers/xai");
    ("@ai-sdk/gateway", "@opencode/ai/providers/vercel-ai-gateway");
    ("@openrouter/ai-sdk-provider", "@opencode/ai/providers/openrouter");
    ("ai-gateway-provider", "@opencode/ai/providers/cloudflare-ai-gateway");
    ("venice-ai-sdk-provider", "@opencode/ai/providers/venice");
  ]

let protocols name =
  [
    ("@ai-sdk/openai-compatible", "@opencode/ai/providers/" ^ name ^ "/chat");
    ("@ai-sdk/anthropic", "@opencode/ai/providers/" ^ name ^ "/messages");
    ("@ai-sdk/openai", "@opencode/ai/providers/" ^ name ^ "/responses");
  ]

let hosts =
  [
    ("alibaba", protocols "alibaba");
    ("alibaba-cn", protocols "alibaba");
    ("alibaba-coding-plan", protocols "alibaba");
    ("alibaba-coding-plan-cn", protocols "alibaba");
    ("alibaba-token-plan", protocols "alibaba");
    ("alibaba-token-plan-cn", protocols "alibaba");
    ( "baseten",
      [ ("@ai-sdk/openai-compatible", "@opencode/ai/providers/baseten") ] );
    ( "cloudflare-ai-gateway",
      [
        ("@ai-sdk/anthropic", "@opencode/ai/providers/cloudflare-ai-gateway");
        ("@ai-sdk/openai", "@opencode/ai/providers/cloudflare-ai-gateway");
        ( "@ai-sdk/openai-compatible",
          "@opencode/ai/providers/cloudflare-ai-gateway" );
        ( "ai-gateway-provider",
          "@opencode/ai/providers/cloudflare-ai-gateway" );
      ] );
    ( "cohere",
      [ ("@ai-sdk/openai-compatible", "@opencode/ai/providers/cohere/chat") ]
    );
    ( "cloudflare-workers-ai",
      [
        ( "@ai-sdk/openai-compatible",
          "@opencode/ai/providers/cloudflare-workers-ai" );
      ] );
    ( "deepseek",
      [ ("@ai-sdk/openai-compatible", "@opencode/ai/providers/deepseek") ] );
    ( "digitalocean",
      [ ("@ai-sdk/openai-compatible", "@opencode/ai/providers/digitalocean") ]
    );
    ( "fireworks-ai",
      [ ("@ai-sdk/openai-compatible", "@opencode/ai/providers/fireworks") ] );
    ( "google-vertex",
      [
        ( "@ai-sdk/openai-compatible",
          "@opencode/ai/providers/google-vertex/chat" );
        ("@ai-sdk/mistral", "@opencode/ai/providers/google-vertex/mistral");
      ] );
    ("kimi-for-coding", protocols "moonshot");
    ("meta", protocols "meta");
    ("minimax", protocols "minimax");
    ("minimax-cn", protocols "minimax");
    ("minimax-coding-plan", protocols "minimax");
    ("minimax-cn-coding-plan", protocols "minimax");
    ("moonshotai", protocols "moonshot");
    ("moonshotai-cn", protocols "moonshot");
    ( "zai",
      [ ("@ai-sdk/openai-compatible", "@opencode/ai/providers/zai/chat") ] );
    ("zai-coding-plan", protocols "zai-coding-plan");
    ( "zhipuai",
      [ ("@ai-sdk/openai-compatible", "@opencode/ai/providers/zai/chat") ] );
    ("zhipuai-coding-plan", protocols "zai-coding-plan");
  ]

(* Old hyphenated Vertex entrypoints that stale configs may still name. *)
let legacy_vertex =
  [
    ( "@opencode/ai/providers/google-vertex-chat",
      "@opencode/ai/providers/google-vertex/chat" );
    ( "@opencode/ai/providers/google-vertex-responses",
      "@opencode/ai/providers/google-vertex/responses" );
    ( "@opencode/ai/providers/google-vertex-interactions",
      "@opencode/ai/providers/google-vertex/interactions" );
    ( "@opencode/ai/providers/google-vertex-mistral",
      "@opencode/ai/providers/google-vertex/mistral" );
  ]

let azure_chat context settings =
  context.shape = Some Completions
  ||
  match settings with
  | Some settings ->
      Json.find "useCompletionUrls" settings = Some (Json.Bool true)
  | None -> false

(* Mantle serves Claude only through Anthropic Messages and GPT-OSS
   only through Chat. *)
let mantle = function
  | None -> "@opencode/ai/providers/amazon-bedrock/mantle"
  | Some model_id ->
      if contains model_id "anthropic." then
        "@opencode/ai/providers/amazon-bedrock/mantle/messages"
      else
        "@opencode/ai/providers/amazon-bedrock/mantle/"
        ^ if contains model_id "gpt-oss" then "chat" else "responses"

let native ?settings context npm =
  let host =
    Option.bind (List.assoc_opt context.provider_id hosts) (fun table ->
        List.assoc_opt npm table)
  in
  match host with
  | Some _ as host -> host
  | None ->
      if npm = "@ai-sdk/amazon-bedrock/mantle" then
        Some (mantle context.model_id)
      else if npm = "@ai-sdk/azure" && azure_chat context settings then
        Some "@opencode/ai/providers/azure/chat"
      else List.assoc_opt npm packages

let resolve specifier input settings =
  let npm = Option.value (package_name (Some specifier)) ~default:specifier in
  let context = input.context in
  let host_table = List.assoc_opt context.provider_id hosts in
  if
    is_aisdk (Some specifier)
    || List.mem_assoc npm packages
    || Option.fold ~none:false ~some:(List.mem_assoc npm) host_table
  then native ?settings context npm
  else if
    npm = "@opencode/ai/providers/amazon-bedrock/mantle"
    || npm = "@opencode/ai/providers/amazon-bedrock-mantle"
  then Some (mantle context.model_id)
  else if List.mem_assoc npm legacy_vertex then
    List.assoc_opt npm legacy_vertex
  else if
    (npm = "@opencode/ai/providers/azure"
    || npm = "@opencode/ai/providers/azure/responses")
    && azure_chat context settings
  then Some "@opencode/ai/providers/azure/chat"
  else if List.mem npm input.builtins then Some npm
  else None

(* --- Legacy settings decoding ---

   The original decodes settings through a lenient schema: known
   fields with the wrong type drop to undefined, unknown fields pass
   through. Nested structs keep only their declared fields
   (additionalModelRequestFields is StructWithRest, so its unknown
   fields pass through too). *)
let lenient_string fields key =
  match List.assoc_opt key fields with
  | Some (Json.String _ as value) -> Some value
  | _ -> None

let lenient_bool fields key =
  match List.assoc_opt key fields with
  | Some (Json.Bool _ as value) -> Some value
  | _ -> None

let lenient_string_record fields key =
  match List.assoc_opt key fields with
  | Some (Json.Object entries)
    when List.for_all
           (fun (_, value) ->
             match value with Json.String _ -> true | _ -> false)
           entries ->
      Some (Json.Object (dedupe entries))
  | _ -> None

let lenient_record fields key =
  match List.assoc_opt key fields with
  | Some (Json.Object entries) -> Some (Json.Object (dedupe entries))
  | _ -> None

let lenient_string_array fields key =
  match List.assoc_opt key fields with
  | Some (Json.Array items)
    when List.for_all
           (fun value -> match value with Json.String _ -> true | _ -> false)
           items ->
      Some (Json.Array items)
  | _ -> None

let decode_credentials value =
  match value with
  | Json.Object fields ->
      let fields = dedupe fields in
      (match
         (lenient_string fields "accessKeyId", lenient_string fields "secretAccessKey")
       with
      | Some _, Some _ ->
          let kept =
            List.filter_map
              (fun key ->
                Option.map
                  (fun value -> (key, value))
                  (lenient_string fields key))
              [ "accessKeyId"; "secretAccessKey"; "sessionToken"; "region" ]
          in
          (* Struct field order is declaration order in the original
             only for constructed objects; a decoded record keeps the
             input order of the surviving keys. *)
          Some
            (Json.Object
               (List.filter_map
                  (fun (key, _) -> List.assoc_opt key kept |> Option.map (fun v -> (key, v)))
                  fields))
      | _ -> None)
  | _ -> None

let decode_reasoning_config value =
  match value with
  | Json.Object fields ->
      let fields = dedupe fields in
      Some
        (Json.Object
           (List.filter_map
              (fun (key, _) ->
                match key with
                | "type" | "display" | "maxReasoningEffort" ->
                    Option.map (fun v -> (key, v)) (lenient_string fields key)
                | "budgetTokens" -> (
                    match List.assoc_opt key fields with
                    | Some (Json.Number _ as value) -> Some (key, value)
                    | _ -> None)
                | _ -> None)
              fields))
  | _ -> None

let decode_additional_fields value =
  match value with
  | Json.Object fields ->
      let fields = dedupe fields in
      Some
        (Json.Object
           (List.filter_map
              (fun (key, value) ->
                match key with
                | "anthropic_beta" ->
                    Option.map
                      (fun v -> (key, v))
                      (lenient_string_array fields key)
                | "output_config" | "reasoning" ->
                    Option.map (fun v -> (key, v)) (lenient_record fields key)
                | _ -> Some (key, value))
              fields))
  | _ -> None

(* Decoded settings as an assoc list; a non-object settings value
   decodes as the empty record, like decoding [{}]. *)
let decode_settings settings =
  let fields = fields_of settings in
  List.filter_map
    (fun (key, value) ->
      let keep decoded = Option.map (fun v -> (key, v)) decoded in
      match key with
      | "apiKey" | "baseURL" | "bearerToken" | "endpoint" | "region"
      | "accessKeyId" | "secretAccessKey" | "sessionToken" | "serviceTier"
      | "appName" | "appUrl" ->
          keep (lenient_string fields key)
      | "headers" | "api_keys" -> keep (lenient_string_record fields key)
      | "extraBody" -> keep (lenient_record fields key)
      | "useCompletionUrls" -> keep (lenient_bool fields key)
      | "auth" -> (
          match value with
          | Json.String ("bearer" | "sigv4") -> Some (key, value)
          | _ -> None)
      | "credentials" -> keep (decode_credentials value)
      | "anthropicBeta" -> keep (lenient_string_array fields key)
      | "reasoningConfig" -> keep (decode_reasoning_config value)
      | "additionalModelRequestFields" -> keep (decode_additional_fields value)
      | _ -> Some (key, value))
    fields

let headers_of_settings fields =
  match List.assoc_opt "headers" fields with
  | Some (Json.Object entries) ->
      Some
        (List.filter_map
           (fun (key, value) ->
             match value with
             | Json.String value -> Some (key, value)
             | _ -> None)
           entries)
  | _ -> None

(* --- options translation (Bedrock / OpenRouter) --- *)

type overlay = {
  overlay_settings : (string * Json.t) list;
  overlay_headers : (string * string) list option;
  overlay_body : Json.t option;
}

(* AI SDK spellings the native Bedrock packages do not read. *)
let bedrock_keys =
  [
    "bearerToken";
    "endpoint";
    "credentials";
    "credentialProvider";
    "accessKeyId";
    "secretAccessKey";
    "sessionToken";
  ]

(* Request settings Converse takes in the body; translated by
   [bedrock_request]. *)
let converse_keys =
  [
    "additionalModelRequestFields";
    "reasoningConfig";
    "anthropicBeta";
    "serviceTier";
  ]

let replace_all text needle replacement =
  let length = String.length needle in
  let buffer = Buffer.create (String.length text) in
  let rec go index =
    if index + length <= String.length text then
      if String.sub text index length = needle then begin
        Buffer.add_string buffer replacement;
        go (index + length)
      end
      else begin
        Buffer.add_char buffer text.[index];
        go (index + 1)
      end
    else Buffer.add_substring buffer text index (String.length text - index)
  in
  go 0;
  Buffer.contents buffer

let bedrock_settings settings converse =
  let credentials_fields =
    match List.assoc_opt "credentials" settings with
    | Some (Json.Object fields) -> fields
    | _ -> settings
  in
  let region =
    match string_field settings "region" with
    | Some _ as region -> region
    | None -> string_field credentials_fields "region"
  in
  let base_url =
    match string_field settings "baseURL" with
    | Some _ as base_url -> base_url
    | None -> string_field settings "endpoint"
  in
  let kept =
    omit_fields settings
      (if converse then bedrock_keys @ converse_keys else bedrock_keys)
  in
  let kept =
    match base_url with
    | None -> kept
    | Some base_url ->
        let base_url =
          match region with
          | None -> base_url
          | Some region -> replace_all base_url "${AWS_REGION}" region
        in
        set_field kept "baseURL" (Json.String base_url)
  in
  let kept =
    match (string_field settings "apiKey", string_field settings "bearerToken") with
    | None, Some bearer -> set_field kept "apiKey" (Json.String bearer)
    | _ -> kept
  in
  match
    ( string_field credentials_fields "accessKeyId",
      string_field credentials_fields "secretAccessKey" )
  with
  | Some access_key_id, Some secret_access_key ->
      let credentials =
        (match region with
        | Some region -> [ ("region", Json.String region) ]
        | None -> [])
        @ [
            ("accessKeyId", Json.String access_key_id);
            ("secretAccessKey", Json.String secret_access_key);
          ]
        @
        match string_field credentials_fields "sessionToken" with
        | Some session_token -> [ ("sessionToken", Json.String session_token) ]
        | None -> []
      in
      set_field kept "credentials" (Json.Object credentials)
  | _ -> kept

(* Claude's enabled budget is a typed setting so the protocol can fit
   it under the output limit. *)
let bedrock_thinking model_id settings =
  match model_id with
  | Some model_id when contains model_id "anthropic" -> (
      match List.assoc_opt "reasoningConfig" settings with
      | Some (Json.Object reasoning)
        when string_field reasoning "type" = Some "enabled" -> (
          match List.assoc_opt "budgetTokens" reasoning with
          | Some budget ->
              Some
                (Json.Object
                   [ ("type", Json.String "enabled"); ("budgetTokens", budget) ])
          | None -> None)
      | _ -> None)
  | _ -> None

let bedrock_request model_id settings =
  let additional =
    match List.assoc_opt "additionalModelRequestFields" settings with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let reasoning =
    match List.assoc_opt "reasoningConfig" settings with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let model_id = Option.value model_id ~default:"" in
  let anthropic = contains model_id "anthropic" in
  let openai = contains model_id "openai." in
  (* gpt-oss (Harmony) takes the flat chat-completions
     [reasoning_effort]; GPT-5.6+ take Responses-style
     [reasoning.effort]. *)
  let harmony = contains model_id "openai.gpt-oss" in
  let effort = string_field reasoning "maxReasoningEffort" in
  let reasoning_type = string_field reasoning "type" in
  let budget = List.assoc_opt "budgetTokens" reasoning in
  let display = string_field reasoning "display" in
  let betas =
    match List.assoc_opt "anthropicBeta" settings with
    | Some (Json.Array items) ->
        List.filter_map
          (function Json.String value -> Some value | _ -> None)
          items
    | _ -> []
  in
  let additional_strings key =
    match List.assoc_opt key additional with
    | Some (Json.Array items) -> items
    | _ -> []
  in
  let additional_record key =
    match List.assoc_opt key additional with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let overlay =
    (if betas = [] then []
     else
       [
         ( "anthropic_beta",
           Json.Array
             (additional_strings "anthropic_beta"
             @ List.map (fun beta -> Json.String beta) betas) );
       ])
    @ (if anthropic && reasoning_type = Some "adaptive" then
         [
           ( "thinking",
             Json.Object
               ([ ("type", Json.String "adaptive") ]
               @
               match display with
               | Some display -> [ ("display", Json.String display) ]
               | None -> []) );
         ]
       else [])
    @ (match (anthropic, effort) with
      | true, Some effort ->
          [
            ( "output_config",
              Json.Object
                (set_field (additional_record "output_config") "effort"
                   (Json.String effort)) );
          ]
      | _ -> [])
    @ (match effort with
      | Some effort when (not anthropic) && openai && harmony ->
          [ ("reasoning_effort", Json.String effort) ]
      | _ -> [])
    @ (match effort with
      | Some effort when (not anthropic) && openai && not harmony ->
          [
            ( "reasoning",
              Json.Object
                (set_field (additional_record "reasoning") "effort"
                   (Json.String effort)) );
          ]
      | _ -> [])
    @
    match effort with
    | Some effort when (not anthropic) && not openai ->
        [
          ( "reasoningConfig",
            Json.Object
              ((match reasoning_type with
               | None | Some "adaptive" -> []
               | Some reasoning_type ->
                   [ ("type", Json.String reasoning_type) ])
              @ (match budget with
                | Some budget -> [ ("budgetTokens", budget) ]
                | None -> [])
              @ [ ("maxReasoningEffort", Json.String effort) ]) );
        ]
    | _ -> []
  in
  let fields =
    match
      merge_overlay (Some (Json.Object additional)) (Some (Json.Object overlay))
    with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let body =
    (if fields = [] then []
     else [ ("additionalModelRequestFields", Json.Object fields) ])
    @
    match string_field settings "serviceTier" with
    | Some service_tier ->
        [ ("serviceTier", Json.Object [ ("type", Json.String service_tier) ]) ]
    | None -> []
  in
  if body = [] then None else Some (Json.Object body)

(* Constructor options the native OpenRouter package takes as headers,
   plus [compatibility], which the native package would otherwise
   forward to the request body. *)
let openrouter_keys = [ "appName"; "appUrl"; "api_keys"; "compatibility" ]

let openrouter_request settings =
  let api_keys =
    match List.assoc_opt "api_keys" settings with
    | Some (Json.Object entries) when entries <> [] ->
        Some (Json.to_string (Json.Object entries))
    | _ -> None
  in
  let base =
    (match string_field settings "appName" with
    | Some app_name -> [ ("X-OpenRouter-Title", app_name) ]
    | None -> [])
    @ (match string_field settings "appUrl" with
      | Some app_url -> [ ("HTTP-Referer", app_url) ]
      | None -> [])
    @
    match api_keys with
    | Some api_keys -> [ ("X-Provider-API-Keys", api_keys) ]
    | None -> []
  in
  match merge_headers (Some base) (headers_of_settings settings) with
  | Some (_ :: _ as headers) -> Some headers
  | _ -> None

let options replacement model_id settings =
  let converse =
    replacement = "@opencode/ai/providers/amazon-bedrock" && model_id <> None
  in
  let kept =
    omit_fields settings
      ([ "headers"; "extraBody"; "useCompletionUrls" ] @ openrouter_keys)
  in
  let thinking =
    if converse then bedrock_thinking model_id settings else None
  in
  let translated_settings =
    if
      String.starts_with ~prefix:"@opencode/ai/providers/amazon-bedrock"
        replacement
    then bedrock_settings kept converse
    else kept
  in
  let translated_settings =
    match thinking with
    | Some thinking -> set_field translated_settings "thinking" thinking
    | None -> translated_settings
  in
  let headers = headers_of_settings settings in
  let body = List.assoc_opt "extraBody" settings in
  (* Later spreads win: a Bedrock request body replaces [extraBody],
     OpenRouter headers replace the settings headers. *)
  let body =
    if converse then
      match bedrock_request model_id settings with
      | Some _ as bedrock_body -> bedrock_body
      | None -> body
    else body
  in
  let headers =
    if replacement = "@opencode/ai/providers/openrouter" then
      match openrouter_request settings with
      | Some _ as openrouter_headers -> openrouter_headers
      | None -> headers
    else headers
  in
  {
    overlay_settings = translated_settings;
    overlay_headers = headers;
    overlay_body = body;
  }

(* --- rewrite --- *)

let rewrite target input =
  match input.specifier with
  | None -> target
  | Some specifier -> (
      let settings =
        decode_settings (Option.value target.settings ~default:(Json.Object []))
      in
      match
        resolve specifier input (Some (Json.Object settings))
      with
      | None -> target
      | Some replacement ->
          let translated = options replacement input.context.model_id settings in
          let package =
            if target.package <> None || replacement <> specifier then
              Some replacement
            else target.package
          in
          (* Without [provider], the native compatible package reports
             every AI SDK-mapped host as [openai-compatible]. *)
          let identity =
            if
              replacement = "@opencode/ai/providers/openai-compatible"
              && not (List.mem specifier input.builtins)
            then
              Some
                (Option.value input.context.canonical
                   ~default:input.context.provider_id)
            else None
          in
          let settings =
            match target.settings with
            | None -> None
            | Some _ ->
                let fields =
                  match identity with
                  | Some provider ->
                      set_field translated.overlay_settings "provider"
                        (Json.String provider)
                  | None -> translated.overlay_settings
                in
                Some (Json.Object fields)
          in
          let variants =
            Option.map
              (List.map (fun (variant : variant) ->
                   let overlay =
                     options replacement input.context.model_id
                       (decode_settings
                          (Option.value variant.settings
                             ~default:(Json.Object [])))
                   in
                   {
                     id = variant.id;
                     settings =
                       (match variant.settings with
                       | None -> None
                       | Some _ -> Some (Json.Object overlay.overlay_settings));
                     headers =
                       merge_headers overlay.overlay_headers variant.headers;
                     body = merge_overlay overlay.overlay_body variant.body;
                   }))
              target.variants
          in
          {
            package;
            settings;
            headers = merge_headers translated.overlay_headers target.headers;
            body = merge_overlay translated.overlay_body target.body;
            variants;
          })

(* --- nativeOptions / sdkSettings ---

   AI SDK provider option names, as v1 configs carry them, and the
   typed [native] options each becomes on a native package's API: a
   name (often the same one), a function giving the options it can
   become, or [null] for a setting only the AI SDK read. These names
   are no API's wire fields, so whatever the API doesn't type is left
   out: a native API would send it as written. A wire field ([store],
   [user], [thinking], [safetySettings], ...) isn't listed and is sent
   like any other key, except under [wire], which maps one onto a
   typed option where the API has one. Amazon Bedrock and OpenRouter
   constructor settings are translated by [rewrite] instead. *)
type option_mapping =
  | Rename of string
  | Map of (Json.t -> (string * Json.t) list)
  | Wire of (Json.t -> (string * Json.t) list)
  | Sdk_only

let option_table =
  [
    (* OpenAI, Azure and the OpenAI-compatible hosts *)
    ("reasoningEffort", Rename "reasoningEffort");
    ("reasoningSummary", Rename "reasoningSummary");
    ("textVerbosity", Rename "textVerbosity");
    ("parallelToolCalls", Rename "parallelToolCalls");
    ("promptCacheKey", Rename "promptCacheKey");
    ("promptCacheRetention", Rename "promptCacheRetention");
    ("safetyIdentifier", Rename "safetyIdentifier");
    ("maxToolCalls", Rename "maxToolCalls");
    ("topLogprobs", Rename "topLogprobs");
    ("previousResponseId", Rename "previousResponseId");
    ("maxCompletionTokens", Rename "maxCompletionTokens");
    (* A number of top log probabilities is Responses' [topLogprobs]. *)
    ( "logprobs",
      Wire
        (function
          | Json.Number _ as value -> [ ("topLogprobs", value) ] | _ -> []) );
    ("logitBias", Sdk_only);
    ("systemMessageMode", Sdk_only);
    ("forceReasoning", Sdk_only);
    (* Anthropic *)
    ("effort", Rename "effort");
    ("cacheControl", Rename "cacheControl");
    ("contextManagement", Rename "contextManagement");
    ( "disableParallelToolUse",
      Map
        (function
          | Json.Bool value -> [ ("parallelToolCalls", Json.Bool (not value)) ]
          | _ -> []) );
    ("sendReasoning", Sdk_only);
    ("structuredOutputMode", Sdk_only);
    ("toolStreaming", Sdk_only);
    (* Google: Interactions spells Gemini's thinking config as a level
       and a summary switch. *)
    ( "thinkingConfig",
      Wire
        (fun value ->
          [ ("thinkingConfig", value) ]
          @ (match value with
            | Json.Object fields -> (
                match List.assoc_opt "thinkingLevel" fields with
                | Some level -> [ ("thinkingLevel", level) ]
                | None -> [])
            | _ -> [])
          @
          match value with
          | Json.Object fields -> (
              match List.assoc_opt "includeThoughts" fields with
              | Some (Json.Bool included) ->
                  [
                    ( "thinkingSummaries",
                      Json.String (if included then "auto" else "none") );
                  ]
              | _ -> [])
          | _ -> []) );
    ("threshold", Sdk_only);
    ("retrievalConfig", Sdk_only);
    (* Mistral *)
    ("safePrompt", Rename "safePrompt");
    ("documentImageLimit", Rename "documentImageLimit");
    ("documentPageLimit", Rename "documentPageLimit");
    (* Groq: a parsed or hidden reasoning format is whether to include
       reasoning. *)
    ( "reasoningFormat",
      Map
        (function
          | Json.String "parsed" -> [ ("includeReasoning", Json.Bool true) ]
          | Json.String "hidden" -> [ ("includeReasoning", Json.Bool false) ]
          | _ -> []) );
    (* Alibaba *)
    ("enableThinking", Rename "enableThinking");
    ("thinkingBudget", Rename "thinkingBudget");
    (* xAI *)
    ("searchParameters", Sdk_only);
    (* Applied by the model resolver: [extraBody] as the body overlay,
       [includeUsage: false] as [streamUsage: false]. *)
    ("extraBody", Sdk_only);
    ("includeUsage", Sdk_only);
    (* Configured the AI SDK provider or call. *)
    ("name", Sdk_only);
    ("strictJsonSchema", Sdk_only);
    ("structuredOutputs", Sdk_only);
    ("supportsStructuredOutputs", Sdk_only);
  ]

(** AI SDK settings no native package reads, for every model type. *)
let sdk_settings =
  List.filter_map
    (fun (key, mapping) ->
      match mapping with Sdk_only -> Some key | _ -> None)
    option_table

(** A native language model's [native] options with AI SDK option
    names mapped onto the typed options of its API ([typed], the
    API's [nativeKeys]). *)
let native_options native typed =
  let typed_options (key, value) =
    match List.assoc_opt key option_table with
    | None | Some Sdk_only -> []
    | Some (Rename name) ->
        if List.mem name typed then [ (name, value) ] else []
    | Some (Map mapping) | Some (Wire mapping) ->
        List.filter (fun (name, _) -> List.mem name typed) (mapping value)
  in
  (* A key the table doesn't list, and a wire field the API has no
     typed option for, are sent as written. *)
  let as_written =
    List.filter
      (fun entry ->
        match List.assoc_opt (fst entry) option_table with
        | None -> true
        | Some (Wire _) -> typed_options entry = []
        | Some _ -> false)
      native
  in
  (* A name spelled as its typed option wins over one another name
     maps to. *)
  let direct entry =
    match List.assoc_opt (fst entry) option_table with
    | Some (Rename _) -> true
    | _ -> false
  in
  dedupe
    (List.concat_map typed_options (List.filter (fun e -> not (direct e)) native)
    @ List.concat_map typed_options (List.filter direct native)
    @ as_written)
