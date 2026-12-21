(* Runner protocol routing extension: the packages Runner_provider
   does not route (OpenAI Responses, Gemini generate-content, Amazon
   Bedrock Converse, Google Vertex Gemini/Messages/Responses, Google
   and Vertex Interactions, Venice Chat/Responses, Cloudflare Workers
   AI and AI Gateway) wired into the session runner with the same
   model selection, settings merge, session headers, timeouts and
   error mapping, aligned with opencode
   packages/ai/src/providers/{openai/responses,
   openai-compatible/responses,google,amazon-bedrock,google-vertex,
   venice,cloudflare-ai-gateway,cloudflare-workers-ai} and
   packages/core/src/model-resolver.ts. Other Chat Completions and
   Anthropic Messages packages keep delegating to Runner_provider
   unchanged; unknown packages keep its unsupported-package wording.

   Auth follows each provider: Responses bearer, Gemini
   x-goog-api-key, Bedrock bearer-or-SigV4 (settings/env/shared
   credentials file), Vertex express api key or OAuth bearer.
   Application-default-credentials token minting and the AWS default
   chain resolve through Credential_chain at prepare time (fresh on
   every request, like the original SDK chains); only a chain that
   produces nothing fails as provider.auth. *)

module RP = Runner_provider
module Vertex = Provider_bedrock.Vertex

type route =
  | Openai_responses
  | Gemini
  | Bedrock_converse
  | Bedrock_mantle_responses
  | Bedrock_mantle_chat
  | Bedrock_mantle_messages
  | Alibaba_responses
  | Meta_responses
  | Meta_messages
  | Vertex_gemini
  | Vertex_messages
  | Vertex_mistral
  | Vertex_responses
  | Google_interactions
  | Vertex_interactions
  | Venice_chat
  | Venice_responses
  | Cloudflare_workers_chat
  | Cloudflare_gateway_chat
  | Cloudflare_gateway_responses
  | Cloudflare_gateway_messages

let route_to_string = function
  | Openai_responses -> Provider_responses.adapter
  | Gemini -> Provider_gemini.adapter
  | Bedrock_converse -> Provider_bedrock.adapter
  | Bedrock_mantle_responses -> "amazon-bedrock-mantle/responses"
  | Bedrock_mantle_chat -> "amazon-bedrock-mantle/chat"
  | Bedrock_mantle_messages -> "amazon-bedrock-mantle/messages"
  | Alibaba_responses -> Provider_alibaba.responses_adapter
  | Meta_responses -> Provider_meta.responses_adapter
  | Meta_messages -> Provider_meta.messages_adapter
  | Vertex_gemini -> "google-vertex/gemini"
  | Vertex_messages -> "google-vertex/messages"
  | Vertex_mistral -> "google-vertex/mistral"
  | Vertex_responses -> "google-vertex/responses"
  | Google_interactions -> Provider_google_inter.google_adapter
  | Vertex_interactions -> "google-vertex/interactions"
  | Venice_chat -> Provider_zai_venice.venice_adapter
  | Venice_responses -> "venice/responses"
  | Cloudflare_workers_chat -> "cloudflare-workers-ai/chat"
  | Cloudflare_gateway_chat -> "cloudflare-ai-gateway/chat"
  | Cloudflare_gateway_responses -> "cloudflare-ai-gateway/responses"
  | Cloudflare_gateway_messages -> "cloudflare-ai-gateway/messages"

let route_of_package package =
  let package = RP.normalize_package package in
  let responses =
    [
      "@opencode/ai/providers/openai";
      "@opencode/ai/providers/openai/responses";
      "@opencode/ai/providers/openai-compatible/responses";
      "@opencode/ai/providers/openai-compatible-responses";
      "@opencode/ai/providers/azure/responses";
      "@opencode/ai/providers/xai/responses";
      "aisdk:@ai-sdk/openai";
      "@ai-sdk/openai";
    ]
  in
  let gemini =
    [
      "@opencode/ai/providers/google";
      "@opencode/ai/providers/google/gemini";
      "aisdk:@ai-sdk/google";
      "@ai-sdk/google";
    ]
  in
  let bedrock =
    [
      "@opencode/ai/providers/amazon-bedrock";
      "@opencode/ai/providers/amazon-bedrock/converse";
      "aisdk:@ai-sdk/amazon-bedrock";
      "@ai-sdk/amazon-bedrock";
    ]
  in
  let vertex_gemini =
    [
      "@opencode/ai/providers/google-vertex";
      "@opencode/ai/providers/google-vertex/gemini";
      "aisdk:@ai-sdk/google-vertex";
      "@ai-sdk/google-vertex";
    ]
  in
  let vertex_messages =
    [
      "@opencode/ai/providers/google-vertex/messages";
      "@opencode/ai/providers/google-vertex-messages";
      "aisdk:@ai-sdk/google-vertex/anthropic";
      "@ai-sdk/google-vertex/anthropic";
    ]
  in
  let vertex_responses =
    [ "@opencode/ai/providers/google-vertex/responses" ]
  in
  let vertex_mistral =
    [ "@opencode/ai/providers/google-vertex/mistral" ]
  in
  if
    package = "@opencode/ai/providers/meta"
    || package = "@opencode/ai/providers/meta/responses"
  then Some Meta_responses
  else if package = "@opencode/ai/providers/meta/messages" then
    Some Meta_messages
  else if package = "@opencode/ai/providers/alibaba/responses" then
    Some Alibaba_responses
  else if
    package = "@opencode/ai/providers/amazon-bedrock/mantle"
    || package = "@opencode/ai/providers/amazon-bedrock/mantle/responses"
  then Some Bedrock_mantle_responses
  else if package = "@opencode/ai/providers/amazon-bedrock/mantle/chat" then
    Some Bedrock_mantle_chat
  else if package = "@opencode/ai/providers/amazon-bedrock/mantle/messages"
  then Some Bedrock_mantle_messages
  else if List.mem package responses then Some Openai_responses
  else if List.mem package gemini then Some Gemini
  else if List.mem package bedrock then Some Bedrock_converse
  else if List.mem package vertex_gemini then Some Vertex_gemini
  else if List.mem package vertex_messages then Some Vertex_messages
  else if List.mem package vertex_mistral then Some Vertex_mistral
  else if List.mem package vertex_responses then Some Vertex_responses
  else if package = "@opencode/ai/providers/google/interactions" then
    Some Google_interactions
  else if
    package = "@opencode/ai/providers/google-vertex/interactions"
    || package = "@opencode/ai/providers/google-vertex-interactions"
  then Some Vertex_interactions
  else if
    package = "@opencode/ai/providers/venice"
    || package = "venice-ai-sdk-provider"
  then Some Venice_chat
  else if package = "@opencode/ai/providers/venice/responses" then
    Some Venice_responses
  else if package = "@opencode/ai/providers/cloudflare-workers-ai" then
    Some Cloudflare_workers_chat
  else if
    package = "@opencode/ai/providers/cloudflare-ai-gateway"
    || package = "ai-gateway-provider"
  then Some Cloudflare_gateway_chat
  else None

(* Legacy/AI-SDK Mantle packages resolve by model id
   (aisdk-native.ts): anthropic. -> Messages, gpt-oss -> Chat,
   otherwise Responses. *)
let route_of_package_model package model_id =
  let package = RP.normalize_package package in
  if
    package = "@opencode/ai/providers/cloudflare-ai-gateway"
    || package = "ai-gateway-provider"
  then
    (* cloudflare-ai-gateway.ts model(): the upstream prefix selects
       the protocol; workers-ai/ and every other model use Chat. *)
    Some
      (if RP.starts_with "openai/" model_id then
         Cloudflare_gateway_responses
       else if RP.starts_with "anthropic/" model_id then
         Cloudflare_gateway_messages
       else Cloudflare_gateway_chat)
  else if
    package = "@opencode/ai/providers/amazon-bedrock-mantle"
    || package = "aisdk:@ai-sdk/amazon-bedrock/mantle"
    || package = "@ai-sdk/amazon-bedrock/mantle"
  then
    Some
      (if Provider_openai.contains_ci model_id "anthropic." then
         Bedrock_mantle_messages
       else if Provider_openai.contains_ci model_id "gpt-oss" then
         Bedrock_mantle_chat
       else Bedrock_mantle_responses)
  else route_of_package package

(* ---------- errors ---------- *)

let error_of_provider (e : Provider_openai.error) =
  (* to-session-error.ts on every route: Console/ChatGPT quota
     refusals, unreachable hosts and certificate failures map to
     their session errors here, not only on the transport path;
     provider.free-limit drives the FreeLimitNotice and the Go
     upsell dialog and settles at once. *)
  let type_, message =
    RP.session_error_of ~problem:e.problem ~message:e.message ~body:e.body
      ~status:e.status ~code:e.code ~http:e.http
  in
  let retryable =
    if type_ = "provider.free-limit" || type_ = "provider.go-active"
    then false
    else
      Provider_transport.retryable_of ~problem:e.problem ~status:e.status
        ~headers:(match e.http with Some http -> http.headers | None -> [])
        ~message:e.message ~code:e.code
  in
  RP.make_provider_error ?code:e.code ~raw_message:e.message ~retryable
    ~type_ ~message ?status:e.status ?retry_after_ms:e.retry_after_ms
    ?body:e.body ?http:e.http ()

let auth_error message =
  RP.make_provider_error ~type_:"provider.auth" ~message ()

let incomplete_stream () =
  error_of_provider
    {
      Provider_openai.message = "The stream ended without a finish event.";
      problem = "incomplete-stream";
      status = None;
      code = None; retry_after_ms = None; body = None; http = None; cause = None;
    }

(* ---------- resolved ---------- *)

type resolved = {
  snapshot : Models_catalog.snapshot;
  model : Models_catalog.model_info;
  variant : Models_catalog.variant option;
  package : string;
  route : route;
  (* Model id as it goes on the wire: Cloudflare Gateway strips or
     rewrites the upstream prefix on its native endpoints and the
     workers-ai/ prefix on Chat; every other route sends model_id. *)
  wire_model_id : string;
  base_url : string;
  url : string;
  auth : Provider_transport.auth;
  auth_source : RP.auth_source;
  credential_id : string option;
  settings : Json.t option;
  headers : (string * string) list;
  (* Provider-generated headers (cf-aig-*, Vertex service tier):
     user/session headers override them, auth replaces its own. *)
  route_headers : (string * string) list;
  require_assistant_content : bool;
  body_overlay : Json.t option;
  timeouts : Provider_transport.timeouts;
  bedrock_auth : Provider_bedrock.auth_plan option;
  vertex_auth : Vertex.auth_plan option;
}

type prepared =
  | Legacy of RP.resolved * Provider_transport.request
  | Extended of resolved * Provider_transport.request

let env_assoc config names =
  List.filter_map
    (fun name ->
      match config.RP.getenv name with
      | Some value when value <> "" -> Some (name, value)
      | _ -> None)
    names

let setting_string settings names =
  match List.find_map (fun name -> RP.json_string_field name settings) names with
  | Some value when value <> "" -> Some value
  | _ -> None

(* settings.apiKey: false is explicit keyless (provider.ts): no
   credential/env/configured secret is sent; caller headers stay.
   A stored credential replaces the setting (model-resolver.ts). *)
let explicit_keyless settings =
  RP.json_field "apiKey" settings = Some (Json.Bool false)

(* encodeURIComponent (Cloudflare account/gateway path segments). *)
let encode_uri_component value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || List.mem c [ '-'; '_'; '.'; '!'; '~'; '*'; '\''; '('; ')' ]
      then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buf

(* URLSearchParams encoding (Endpoint.applyQuery): space is '+',
   alphanumerics and *-._ stay, everything else percent-encodes. *)
let encode_query_component value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || List.mem c [ '*'; '-'; '.'; '_' ]
      then Buffer.add_char buf c
      else if c = ' ' then Buffer.add_char buf '+'
      else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buf

(* Endpoint.applyQuery: set each parameter, replacing any existing
   values for the same key and keeping unrelated query pairs. *)
let apply_query url pairs =
  match pairs with
  | [] -> url
  | _ ->
      let base, existing =
        match String.index_opt url '?' with
        | None -> (url, [])
        | Some i ->
            let query =
              String.sub url (i + 1) (String.length url - i - 1)
            in
            ( String.sub url 0 i,
              if query = "" then [] else String.split_on_char '&' query )
      in
      let key_of pair =
        match String.index_opt pair '=' with
        | Some i -> String.sub pair 0 i
        | None -> pair
      in
      let kept =
        List.filter
          (fun pair ->
            not
              (List.exists
                 (fun (name, _) -> encode_query_component name = key_of pair)
                 pairs))
          existing
      in
      base ^ "?"
      ^ String.concat "&"
          (kept
          @ List.map
              (fun (name, value) ->
                encode_query_component name ^ "="
                ^ encode_query_component value)
              pairs)

(* settings.queryParams: string values only, in declaration order. *)
let query_params settings =
  match RP.json_field "queryParams" settings with
  | Some (Json.Object fields) ->
      List.filter_map
        (function name, Json.String value -> Some (name, value) | _ -> None)
        fields
  | _ -> []

(* Key-method form answers ride credential metadata (Cloudflare
   accountId/gatewayId, plugin/provider/credential-settings.ts). *)
let credential_metadata_string config snapshot name =
  match
    Credential.active_entry config.RP.credentials (RP.integration_id snapshot)
  with
  | Some { value = Credential.Key { metadata = Some fields; _ }; _ } -> (
      match List.assoc_opt name fields with
      | Some (Json.String value) when value <> "" -> Some value
      | _ -> None)
  | _ -> None

(* Stored credential, then environment, then settings secrets, in the
   same precedence Runner_provider.resolve_auth uses. Returns the
   secret plus whether it arrived as a bearer-style token. *)
let resolve_secret config snapshot (model : Models_catalog.model_info) settings
    ~env_names =
  let provider = snapshot.Models_catalog.provider in
  match provider.identity with
  | Some identity ->
      (* Shared sign-in: identity token only, no saved key, no
         credentialID (see Runner_provider.resolve_auth). *)
      Ok (None, RP.Identity_token identity, None)
  | None -> (
  let credential =
    Credential.active_entry config.RP.credentials (RP.integration_id snapshot)
  in
  match credential with
  | Some entry -> (
      match RP.resolved_credential_value config entry with
      | Error _ as error -> error
      | Ok value -> (
      match value with
      | Credential.Key { key; _ } when key <> "" ->
          Ok (Some (key, `Api_key), RP.Stored_credential entry.id, Some entry.id)
      | Credential.OAuth { access; _ } when access <> "" ->
          Ok
            ( Some (access, `Bearer),
              RP.Stored_credential entry.id,
              Some entry.id )
      | Credential.External _
        when provider.activation = Models_catalog.Enabled ->
          Ok (None, RP.Keyless, Some entry.id)
      | _ -> Error (auth_error "Authorization failed")))
  | None when explicit_keyless settings -> Ok (None, RP.Keyless, None)
  | None -> (
      match Provider_env.lookup ~getenv:config.RP.getenv env_names with
      | Some (name, secret) ->
          Ok (Some (secret, `Api_key), RP.Environment name, None)
      | None -> (
          let configured =
            match
              setting_string settings [ "apiKey"; "gatewayApiKey" ]
            with
            | Some secret -> Some (secret, `Api_key)
            | None ->
                Option.map
                  (fun secret -> (secret, `Bearer))
                  (setting_string settings [ "authToken"; "accessToken" ])
          in
          match configured with
          | Some secret -> Ok (Some secret, RP.Configured_settings, None)
          | None ->
              if provider.activation = Models_catalog.Enabled then
                Ok (None, RP.Keyless, None)
              else
                Error
                  (RP.model_unavailable provider.id model.id))))

let trim_trailing_slashes = RP.trim_trailing_slashes

let join_path base path =
  let base = trim_trailing_slashes (String.trim base) in
  if RP.ends_with path base then base else base ^ path

(* ---------- Bedrock credentials ---------- *)

let bedrock_env_names =
  [
    "AWS_BEARER_TOKEN_BEDROCK";
    "AWS_ACCESS_KEY_ID";
    "AWS_SECRET_ACCESS_KEY";
    "AWS_SESSION_TOKEN";
    "AWS_REGION";
    "AWS_DEFAULT_REGION";
    "AWS_PROFILE";
  ]

let shared_credentials config profile =
  let path =
    match config.RP.getenv "AWS_SHARED_CREDENTIALS_FILE" with
    | Some path when path <> "" -> path
    | _ ->
        Filename.concat
          (Option.value (config.RP.getenv "HOME") ~default:"")
          ".aws/credentials"
  in
  if not (Sys.file_exists path) then None
  else
    let ic = open_in path in
    let section = ref "" in
    let values = ref [] in
    (try
       while true do
         let line = String.trim (input_line ic) in
         if String.length line >= 2 && line.[0] = '[' then
           section :=
             String.trim
               (String.sub line 1
                  (max 0 (String.length line - 2)))
         else if !section = profile then
           match String.index_opt line '=' with
           | Some i ->
               values :=
                 ( String.trim (String.sub line 0 i),
                   String.trim
                     (String.sub line (i + 1) (String.length line - i - 1)) )
                 :: !values
           | None -> ()
       done
     with End_of_file -> ());
    close_in ic;
    match
      ( List.assoc_opt "aws_access_key_id" !values,
        List.assoc_opt "aws_secret_access_key" !values )
    with
    | Some access_key_id, Some secret_access_key ->
        Some
          {
            Provider_bedrock.region = "";
            access_key_id;
            secret_access_key;
            session_token = List.assoc_opt "aws_session_token" !values;
          }
    | _ -> None

let bedrock_credentials config settings =
  let from_settings =
    match RP.json_field "credentials" settings with
    | Some (Json.Object _ as json) -> (
        let field name = RP.json_string_field name (Some json) in
        match (field "accessKeyId", field "secretAccessKey") with
        | Some access_key_id, Some secret_access_key ->
            Some
              {
                Provider_bedrock.region =
                  Option.value (field "region") ~default:"";
                access_key_id;
                secret_access_key;
                session_token = field "sessionToken";
              }
        | _ -> None)
    | _ -> None
  in
  match from_settings with
  | Some _ as credentials -> credentials
  | None -> (
      match
        ( config.RP.getenv "AWS_ACCESS_KEY_ID",
          config.RP.getenv "AWS_SECRET_ACCESS_KEY" )
      with
      | Some access_key_id, Some secret_access_key
        when access_key_id <> "" && secret_access_key <> "" ->
          Some
            {
              Provider_bedrock.region = "";
              access_key_id;
              secret_access_key;
              session_token = config.RP.getenv "AWS_SESSION_TOKEN";
            }
      | _ -> None)

(* ---------- resolve ---------- *)

(* Model selection: Runner_provider availability only counts stored
   credentials, environment keys and settings.apiKey. Bedrock SigV4
   credentials/profile and Vertex project/accessToken also make the
   provider usable in the original, so an explicit extended-route
   model with those present selects from the raw catalog. *)
let select_model config (request : Session_runner.request) =
  match RP.select_model config request with
  | Ok _ as ok -> ok
  | Error _ as error ->
      if request.model.providerID = "" || request.model.id = "" then error
      else
        match
          RP.find_available config.RP.catalog request.model.providerID
            request.model.id
        with
        | None -> error
        | Some (snapshot, model) -> (
            match RP.package_of snapshot model with
            | Some package
              when route_of_package_model package model.model_id <> None ->
                let settings =
                  RP.merge_json_options
                    [ snapshot.provider.settings; model.settings ]
                in
                let has_settings =
                  List.exists
                    (fun name -> RP.json_string_field name settings <> None)
                    [
                      "apiKey"; "gatewayApiKey"; "accessToken"; "authToken";
                      "project"; "profile"; "accountId"; "baseURL";
                    ]
                  || explicit_keyless settings
                  || RP.json_field "credentials" settings <> None
                in
                let has_env =
                  List.exists
                    (fun name ->
                      match config.RP.getenv name with
                      | Some value -> value <> ""
                      | None -> false)
                    (bedrock_env_names
                    @ [
                        "GOOGLE_VERTEX_PROJECT";
                        "GOOGLE_CLOUD_PROJECT";
                        "GOOGLE_VERTEX_API_KEY";
                        "GOOGLE_GENERATIVE_AI_API_KEY";
                        "GEMINI_API_KEY";
                        "GOOGLE_API_KEY";
                        "VENICE_API_KEY";
                        "CLOUDFLARE_API_TOKEN";
                        "CF_AIG_TOKEN";
                        "CLOUDFLARE_API_KEY";
                        "CLOUDFLARE_WORKERS_AI_TOKEN";
                        "CLOUDFLARE_ACCOUNT_ID";
                      ])
                in
                let has_credential =
                  Credential.list config.RP.credentials
                    (RP.integration_id snapshot)
                  <> []
                in
                if has_settings || has_env || has_credential then
                  Ok (snapshot, model, request.model.variant)
                else error
            | _ -> error)


let resolve config (request : Session_runner.request) =
  match select_model config request with
  | Error _ as error -> error
  | Ok (snapshot, model, variant_id) -> (
      match RP.resolve_variant model variant_id with
      | Error _ as error -> error
      | Ok variant -> (
          match RP.package_of snapshot model with
          | None ->
              Error
                (RP.no_route
                   (Printf.sprintf "Unsupported package for %s/%s: %s"
                      model.provider_id model.id "unknown"))
          | Some package -> (
              match route_of_package_model package model.model_id with
              | None ->
                  Error
                    (RP.no_route
                       (Printf.sprintf "Unsupported package for %s/%s: %s"
                          model.provider_id model.id package))
              | Some route ->
                  let settings =
                    RP.merge_json_options
                      [
                        snapshot.provider.settings;
                        model.settings;
                        Option.bind variant (fun v -> v.settings);
                        Some request.agent.request.settings;
                      ]
                  in
                  let headers =
                    RP.merge_header_options
                      [
                        snapshot.provider.headers;
                        model.headers;
                        Option.bind variant (fun v -> v.headers);
                        Some request.agent.request.headers;
                      ]
                  in
                  let body_overlay =
                    RP.merge_json_options
                      [
                        snapshot.provider.body;
                        model.body;
                        Option.bind variant (fun v -> v.body);
                        Some request.agent.request.body;
                      ]
                  in
                  let configured_base = RP.json_string_field "baseURL" settings in
                  let substitute base_url =
                    RP.substitute_variables config
                      ~provider_id:model.provider_id ~model_id:model.id
                      settings base_url
                  in
                  let base_required () =
                    Error
                      (RP.no_route
                         (Printf.sprintf
                            "Cannot initialize %s/%s: baseURL is required"
                            model.provider_id model.id))
                  in
                  (* Identity prepare (model-resolver.ts): filled
                     headers, and a named identity replaces the
                     configured key on every route. *)
                  let identity =
                    RP.identity_apply config snapshot headers
                  in
                  let finish ~base_url ~url ~auth ~auth_source ~credential_id
                      ?bedrock_auth ?vertex_auth
                      ?(wire_model_id = model.model_id)
                      ?(route_headers = [])
                      ?(require_assistant_content = false) () =
                    match identity with
                    | Error _ as error -> error
                    | Ok (headers, identity_auth) ->
                        let auth, auth_source, credential_id =
                          match identity_auth with
                          | Some override -> override
                          | None -> (auth, auth_source, credential_id)
                        in
                        Ok
                          {
                        snapshot;
                        model;
                        variant;
                        package;
                        route;
                        wire_model_id;
                        base_url;
                        url;
                        auth;
                        auth_source;
                        credential_id;
                        settings;
                        headers;
                        route_headers;
                        require_assistant_content;
                        body_overlay;
                            timeouts = RP.timeouts_of config settings model;
                            bedrock_auth;
                            vertex_auth;
                          }
                  in
                  let with_secret ~env_names ~make_auth ~base_url ~url
                      ?wire_model_id ?route_headers
                      ?require_assistant_content () =
                    match identity with
                    | Ok (_, Some _) ->
                        finish ~base_url ~url
                          ~auth:Provider_transport.No_auth
                          ~auth_source:RP.Keyless ~credential_id:None
                          ?wire_model_id ?route_headers
                          ?require_assistant_content ()
                    | _ -> (
                        match
                          resolve_secret config snapshot model settings
                            ~env_names
                        with
                    | Error _ as error -> error
                    | Ok (secret, auth_source, credential_id) ->
                            finish ~base_url ~url
                              ~auth:(make_auth secret)
                              ~auth_source ~credential_id ?wire_model_id
                              ?route_headers ?require_assistant_content ())
                  in
                  (match route with
                   | Openai_responses -> (
                       let base =
                         RP.first_some
                           [
                             configured_base;
                             (if
                                package
                                = "@opencode/ai/providers/openai/responses"
                                || model.provider_id = "openai"
                              then Some Provider_responses.default_base_url
                              else None);
                           ]
                       in
                       match base with
                       | None -> base_required ()
                       | Some base -> (
                           match substitute base with
                           | Error _ as error -> error
                           | Ok base_url ->
                               with_secret
                                 ~env_names:
                                   (if snapshot.environment = [] then
                                      Provider_env.env_names model.provider_id
                                    else snapshot.environment)
                                 ~make_auth:(function
                                   | Some (secret, _) ->
                                       Provider_transport.openai_auth secret
                                   | None -> Provider_transport.No_auth)
                                 ~base_url
                                 ~url:(join_path base_url Provider_responses.path) ()))
                   | Gemini -> (
                       let base =
                         Option.value configured_base
                           ~default:Provider_gemini.default_base_url
                       in
                       match substitute base with
                       | Error _ as error -> error
                       | Ok base_url ->
                           with_secret
                             ~env_names:
                               (if snapshot.environment = [] then
                                  [
                                    "GOOGLE_GENERATIVE_AI_API_KEY";
                                    "GEMINI_API_KEY";
                                    "GOOGLE_API_KEY";
                                  ]
                                else snapshot.environment)
                             ~make_auth:(function
                               | Some (secret, `Bearer) ->
                                   Provider_transport.api_key secret
                               | Some (secret, `Api_key) ->
                                   Provider_transport.api_key
                                     ~header:"x-goog-api-key" secret
                               | None -> Provider_transport.No_auth)
                             ~base_url
                             ~url:
                               (join_path base_url
                                  (Provider_gemini.path model.model_id)) ())
                   | ( Bedrock_converse | Bedrock_mantle_responses
                     | Bedrock_mantle_chat | Bedrock_mantle_messages ) -> (
                       let env = env_assoc config bedrock_env_names in
                       let stored_key =
                         match
                           Credential.active_entry config.RP.credentials
                             (RP.integration_id snapshot)
                         with
                         | Some { value = Credential.Key { key; _ }; _ }
                           when key <> "" ->
                             Some key
                         | _ -> None
                       in
                       let api_key =
                         RP.first_some
                           [ setting_string settings [ "apiKey" ]; stored_key ]
                       in
                       let mode =
                         match setting_string settings [ "auth" ] with
                         | Some "bearer" -> Some Provider_bedrock.Bearer
                         | Some "sigv4" -> Some Provider_bedrock.Sigv4
                         | _ -> None
                       in
                       let profile =
                         RP.first_some
                           [
                             setting_string settings [ "profile" ];
                             config.RP.getenv "AWS_PROFILE";
                           ]
                       in
                       let credentials = bedrock_credentials config settings in
                       match
                         Provider_bedrock.resolve_auth
                           ~name:
                             (if route = Bedrock_converse then
                                "Amazon Bedrock"
                              else "Amazon Bedrock Mantle")
                           ?api_key ?credentials ?profile
                           ?region:(setting_string settings [ "region" ])
                           ?mode ~env ()
                       with
                       | Error e -> Error (error_of_provider e)
                       | Ok plan -> (
                           let plan =
                             match plan with
                             | Provider_bedrock.Default_chain
                                 { region; profile } -> (
                                 match
                                   shared_credentials config
                                     (Option.value profile ~default:"default")
                                 with
                                 | Some credentials ->
                                     Provider_bedrock.Sigv4_auth
                                       { credentials with region }
                                 | None -> plan)
                             | plan -> plan
                           in
                           let region =
                             match plan with
                             | Provider_bedrock.Sigv4_auth credentials ->
                                 credentials.region
                             | Provider_bedrock.Default_chain { region; _ } ->
                                 region
                             | Provider_bedrock.Bearer_auth _ ->
                                 Provider_bedrock.resolve_region
                                   ?region:
                                     (setting_string settings [ "region" ])
                                   ~env ()
                           in
                           let base =
                             Option.value configured_base
                               ~default:
                                 (match route with
                                  | Bedrock_converse ->
                                      Provider_bedrock.base_url region
                                  | Bedrock_mantle_messages ->
                                      Provider_bedrock.mantle_base_url region
                                        "/anthropic/v1"
                                  | _ ->
                                      Provider_bedrock.mantle_base_url region
                                        "/v1")
                           in
                           match substitute base with
                           | Error _ as error -> error
                           | Ok base_url ->
                               finish ~base_url
                                 ~url:
                                   (join_path base_url
                                      (match route with
                                       | Bedrock_converse ->
                                           Provider_bedrock.path
                                             model.model_id
                                       | Bedrock_mantle_chat ->
                                           Provider_openai.path
                                       | Bedrock_mantle_messages ->
                                           Provider_anthropic.path
                                       | _ -> Provider_responses.path))
                                 ~auth:Provider_transport.No_auth
                                 ~auth_source:
                                   (if stored_key <> None then
                                      RP.Configured_settings
                                    else RP.Keyless)
                                 ~credential_id:
                                   (Option.map
                                      (fun (entry : Credential.entry) ->
                                        entry.id)
                                      (Credential.active_entry
                                         config.RP.credentials
                                         (RP.integration_id snapshot)))
                                 ~bedrock_auth:plan ()))
                   | Alibaba_responses -> (
                       match
                         Provider_alibaba.resolve_placement
                           ?region:(setting_string settings [ "region" ])
                           ?workspace_id:
                             (setting_string settings [ "workspaceID" ])
                           ?base_url:configured_base ()
                       with
                       | Error error -> Error (error_of_provider error)
                       | Ok placement -> (
                           let base = placement.responses_base_url in
                           match substitute base with
                           | Error _ as error -> error
                           | Ok base_url ->
                               with_secret
                                 ~env_names:Provider_alibaba.env_keys
                                 ~make_auth:(function
                                   | Some (secret, _) ->
                                       Provider_transport.openai_auth secret
                                   | None -> Provider_transport.No_auth)
                                 ~base_url
                                 ~url:
                                   (join_path base_url
                                      Provider_responses.path)
                                 ()))
                   | Meta_responses | Meta_messages -> (
                       let base =
                         Option.value configured_base
                           ~default:Provider_meta.default_base_url
                       in
                       match substitute base with
                       | Error _ as error -> error
                       | Ok base_url ->
                           with_secret
                             ~env_names:
                               (if snapshot.environment = [] then
                                  [ Provider_meta.env_var ]
                                else snapshot.environment)
                             ~make_auth:(function
                               | Some (secret, _) ->
                                   Provider_transport.openai_auth secret
                               | None -> Provider_transport.No_auth)
                             ~base_url
                             ~url:
                               (join_path base_url
                                  (match route with
                                   | Meta_messages ->
                                       Provider_meta.messages_path
                                   | _ -> Provider_meta.responses_path)) ())
                   | Google_interactions -> (
                       let base =
                         Option.value configured_base
                           ~default:
                             Provider_google_inter.google_default_base_url
                       in
                       match substitute base with
                       | Error _ as error -> error
                       | Ok base_url ->
                           with_secret
                             ~env_names:
                               [
                                 "GOOGLE_GENERATIVE_AI_API_KEY";
                                 "GEMINI_API_KEY";
                                 "GOOGLE_API_KEY";
                               ]
                             ~make_auth:(function
                               | Some (secret, `Bearer) ->
                                   Provider_transport.api_key secret
                               | Some (secret, `Api_key) ->
                                   (* google-ai-plan http.request: the
                                      per-user-quota endpoint takes a
                                      bearer token, rejects keys. *)
                                   if snapshot.provider.id = "google-ai-plan"
                                   then Provider_transport.api_key secret
                                   else
                                     Provider_transport.api_key
                                       ~header:"x-goog-api-key" secret
                               | None -> Provider_transport.No_auth)
                             ~base_url
                             ~url:
                               (let url =
                                  join_path base_url
                                    Provider_google_inter.google_path
                                in
                                if snapshot.provider.id = "google-ai-plan"
                                then
                                  Subscription_models.Google_quota
                                  .rewrite_url url
                                else url)
                             ())
                   | Venice_chat | Venice_responses -> (
                       let base =
                         Option.value configured_base
                           ~default:Provider_zai_venice.venice_base_url
                       in
                       match substitute base with
                       | Error _ as error -> error
                       | Ok base_url ->
                           with_secret
                             ~env_names:[ Provider_zai_venice.venice_env ]
                             ~make_auth:(function
                               | Some (secret, _) ->
                                   Provider_transport.openai_auth secret
                               | None -> Provider_transport.No_auth)
                             ~base_url
                             ~url:
                               (apply_query
                                  (join_path base_url
                                     (match route with
                                      | Venice_responses ->
                                          Provider_responses.path
                                      | _ -> Provider_zai_venice.venice_path))
                                  (query_params settings))
                             ())
                   | Cloudflare_workers_chat | Cloudflare_gateway_chat
                   | Cloudflare_gateway_responses
                   | Cloudflare_gateway_messages -> (
                       let gateway = route <> Cloudflare_workers_chat in
                       let native = gateway && configured_base = None in
                       let account_id =
                         RP.first_some
                           [
                             credential_metadata_string config snapshot
                               "accountId";
                             setting_string settings [ "accountId" ];
                             config.RP.getenv "CLOUDFLARE_ACCOUNT_ID";
                           ]
                       in
                       let gateway_id =
                         let raw =
                           RP.first_some
                             [
                               credential_metadata_string config snapshot
                                 "gatewayId";
                               setting_string settings [ "gatewayId" ];
                               config.RP.getenv "CLOUDFLARE_GATEWAY_ID";
                             ]
                         in
                         match Option.map String.trim raw with
                         | Some id when id <> "" -> id
                         | _ -> "default"
                       in
                       let config_error message =
                         Error
                           (error_of_provider
                              (Provider_openai.classify ~message ()))
                       in
                       let rest_base () =
                         match configured_base with
                         | Some base -> Ok base
                         | None -> (
                             match account_id with
                             | Some account ->
                                 Ok
                                   (Printf.sprintf
                                      "https://api.cloudflare.com/client/v4/accounts/%s/ai/v1"
                                      (encode_uri_component account))
                             | None ->
                                 config_error
                                   (if gateway then
                                      "CloudflareAIGateway.configure \
                                       requires accountId unless baseURL \
                                       is supplied"
                                    else
                                      "CloudflareWorkersAI.configure \
                                       requires accountId unless baseURL \
                                       is supplied"))
                       in
                       let located =
                         match route with
                         | Cloudflare_gateway_responses
                         | Cloudflare_gateway_messages
                           when native -> (
                             match account_id with
                             | None ->
                                 config_error
                                   "CloudflareAIGateway.configure \
                                    requires accountId unless baseURL is \
                                    supplied"
                             | Some account ->
                                 let segment =
                                   if
                                     route
                                     = Cloudflare_gateway_responses
                                   then "openai"
                                   else "anthropic/v1"
                                 in
                                 Ok
                                   (Printf.sprintf
                                      "https://gateway.ai.cloudflare.com/v1/%s/%s/%s"
                                      (encode_uri_component account)
                                      (encode_uri_component gateway_id)
                                      segment))
                         | _ -> rest_base ()
                       in
                       match located with
                       | Error _ as error -> error
                       | Ok base -> (
                           match substitute base with
                           | Error _ as error -> error
                           | Ok base_url ->
                               let strip_prefix prefix value =
                                 if RP.starts_with prefix value then
                                   String.sub value (String.length prefix)
                                     (String.length value
                                      - String.length prefix)
                                 else value
                               in
                               let wire_model_id =
                                 match route with
                                 | Cloudflare_gateway_responses when native ->
                                     strip_prefix "openai/" model.model_id
                                 | Cloudflare_gateway_messages when native ->
                                     strip_prefix "anthropic/"
                                       model.model_id
                                     |> String.map (function
                                          | '.' -> '-'
                                          | c -> c)
                                 | Cloudflare_gateway_chat ->
                                     strip_prefix "workers-ai/"
                                       model.model_id
                                 | _ -> model.model_id
                               in
                               let require_assistant_content =
                                 route = Cloudflare_workers_chat
                                 || (route = Cloudflare_gateway_chat
                                     && RP.starts_with "workers-ai/"
                                          model.model_id)
                               in
                               let option_headers =
                                 if not gateway then []
                                 else
                                   let number_string = function
                                     | Json.Number raw -> (
                                         match float_of_string_opt raw with
                                         | Some value
                                           when Float.is_integer value ->
                                             Some
                                               (string_of_int
                                                  (int_of_float value))
                                         | Some value ->
                                             Some (Printf.sprintf "%g" value)
                                         | None -> None)
                                     | _ -> None
                                   in
                                   let bool_string = function
                                     | Json.Bool value ->
                                         Some (string_of_bool value)
                                     | _ -> None
                                   in
                                   List.filter_map
                                     (fun (name, value) ->
                                       Option.map
                                         (fun value -> (name, value))
                                         value)
                                     [
                                       ( "cf-aig-metadata",
                                         Option.map Json.to_string
                                           (RP.json_field "metadata" settings)
                                       );
                                       ( "cf-aig-cache-ttl",
                                         Option.bind
                                           (RP.json_field "cacheTtl" settings)
                                           number_string );
                                       ( "cf-aig-cache-key",
                                         RP.json_string_field "cacheKey"
                                           settings );
                                       ( "cf-aig-skip-cache",
                                         Option.bind
                                           (RP.json_field "skipCache"
                                              settings)
                                           bool_string );
                                       ( "cf-aig-collect-log",
                                         Option.bind
                                           (RP.json_field "collectLog"
                                              settings)
                                           bool_string );
                                     ]
                               in
                               let route_headers =
                                 option_headers
                                 @
                                 if
                                   gateway
                                   && not
                                        (native
                                        && (route
                                            = Cloudflare_gateway_responses
                                            || route
                                               = Cloudflare_gateway_messages))
                                 then [ ("cf-aig-gateway-id", gateway_id) ]
                                 else []
                               in
                               let url =
                                 join_path base_url
                                   (match route with
                                    | Cloudflare_gateway_responses ->
                                        Provider_responses.path
                                    | Cloudflare_gateway_messages ->
                                        Provider_anthropic.path
                                    | _ -> Provider_openai.path)
                               in
                               let env_names =
                                 if gateway then
                                   [ "CLOUDFLARE_API_TOKEN"; "CF_AIG_TOKEN" ]
                                 else
                                   [
                                     "CLOUDFLARE_API_KEY";
                                     "CLOUDFLARE_WORKERS_AI_TOKEN";
                                     "CLOUDFLARE_API_TOKEN";
                                   ]
                               in
                               let make_auth secret =
                                 match secret with
                                 | None -> Provider_transport.No_auth
                                 | Some secret ->
                                     if
                                       native
                                       && (route
                                           = Cloudflare_gateway_responses
                                           || route
                                              = Cloudflare_gateway_messages)
                                     then
                                       Provider_transport.api_key
                                         ~header:"cf-aig-authorization"
                                         ~prefix:"Bearer " secret
                                     else
                                       Provider_transport.openai_auth secret
                               in
                               let finish_secret secret auth_source
                                   credential_id =
                                 finish ~base_url ~url
                                   ~auth:(make_auth secret) ~auth_source
                                   ~credential_id ~wire_model_id
                                   ~route_headers ~require_assistant_content
                                   ()
                               in
                               (match identity with
                                | Ok (_, Some _) ->
                                    finish_secret None RP.Keyless None
                                | _ -> (
                                    let stored =
                                      Credential.active_entry
                                        config.RP.credentials
                                        (RP.integration_id snapshot)
                                    in
                                    let stored_id =
                                      Option.map
                                        (fun (entry : Credential.entry) ->
                                          entry.id)
                                        stored
                                    in
                                    (* gatewayApiKey ?? apiKey, and the
                                       credential only replaces apiKey:
                                       an explicit gatewayApiKey wins
                                       over the stored credential too. *)
                                    match
                                      if gateway then
                                        setting_string settings
                                          [ "gatewayApiKey" ]
                                      else None
                                    with
                                    | Some secret ->
                                        finish_secret (Some secret)
                                          RP.Configured_settings stored_id
                                    | None -> (
                                        match stored with
                                        | Some entry -> (
                                            match
                                              RP.resolved_credential_value
                                                config entry
                                            with
                                            | Error _ as error -> error
                                            | Ok value -> (
                                                match value with
                                                | Credential.Key { key; _ }
                                                  when key <> "" ->
                                                    finish_secret (Some key)
                                                      (RP.Stored_credential
                                                         entry.id)
                                                      (Some entry.id)
                                                | Credential.OAuth
                                                    { access; _ }
                                                  when access <> "" ->
                                                    finish_secret
                                                      (Some access)
                                                      (RP.Stored_credential
                                                         entry.id)
                                                      (Some entry.id)
                                                | Credential.External _
                                                  when
                                                    snapshot.provider
                                                      .activation
                                                    = Models_catalog.Enabled
                                                  ->
                                                    finish_secret None
                                                      RP.Keyless
                                                      (Some entry.id)
                                                | _ ->
                                                    Error
                                                      (auth_error
                                                         "Authorization \
                                                          failed")))
                                        | None
                                          when explicit_keyless settings ->
                                            finish_secret None RP.Keyless None
                                        | None -> (
                                            match
                                              Provider_env.lookup
                                                ~getenv:config.RP.getenv
                                                env_names
                                            with
                                            | Some (name, secret) ->
                                                finish_secret (Some secret)
                                                  (RP.Environment name) None
                                            | None -> (
                                                match
                                                  setting_string settings
                                                    [
                                                      "apiKey"; "authToken";
                                                      "accessToken";
                                                    ]
                                                with
                                                | Some secret ->
                                                    finish_secret
                                                      (Some secret)
                                                      RP.Configured_settings
                                                      None
                                                | None ->
                                                    if
                                                      snapshot.provider
                                                        .activation
                                                      = Models_catalog.Enabled
                                                    then
                                                      finish_secret None
                                                        RP.Keyless None
                                                    else
                                                      Error
                                                        (RP.model_unavailable
                                                           model.provider_id
                                                           model.id))))))))
                   | Vertex_gemini | Vertex_messages | Vertex_mistral
                   | Vertex_responses | Vertex_interactions -> (
                       let env =
                         env_assoc config
                           [
                             "GOOGLE_VERTEX_API_KEY";
                             "GOOGLE_VERTEX_PROJECT";
                             "GOOGLE_CLOUD_PROJECT";
                             "GCP_PROJECT";
                             "GCLOUD_PROJECT";
                             "GOOGLE_VERTEX_LOCATION";
                             "GOOGLE_CLOUD_LOCATION";
                             "VERTEX_LOCATION";
                           ]
                       in
                       let project =
                         Vertex.resolve_project
                           ?project:(setting_string settings [ "project" ])
                           ~env ()
                       in
                       let location =
                         Vertex.resolve_location
                           ?location:(setting_string settings [ "location" ])
                           ~env ()
                       in
                       let stored =
                         Credential.active_entry config.RP.credentials
                           (RP.integration_id snapshot)
                       in
                       let stored_key, stored_token =
                         match stored with
                         | Some { value = Credential.Key { key; _ }; _ }
                           when key <> "" ->
                             (Some key, None)
                         | Some { value = Credential.OAuth { access; _ }; _ }
                           when access <> "" ->
                             (None, Some access)
                         | _ -> (None, None)
                       in
                       let api_key =
                         RP.first_some
                           [ setting_string settings [ "apiKey" ]; stored_key ]
                       in
                       let access_token =
                         RP.first_some
                           [
                             setting_string settings
                               [ "accessToken"; "authToken" ];
                             stored_token;
                           ]
                       in
                       match
                         if
                           explicit_keyless settings && stored = None
                           && access_token = None
                         then Ok Vertex.No_auth
                         else
                           Vertex.resolve_auth ?access_token ?api_key ?project
                             ?location:(setting_string settings [ "location" ])
                             ~env ()
                       with
                       | Error e -> Error (error_of_provider e)
                       | Ok plan -> (
                           let oauth_only label =
                             match plan with
                             | Vertex.Express_api_key _ ->
                                 Error
                                   (error_of_provider
                                      (Vertex.oauth_only_error label))
                             | _ -> Ok ()
                           in
                           let located =
                             match route with
                             | Vertex_gemini -> (
                                 match
                                   Vertex.publisher_base_url
                                     ?base_url:configured_base ?api_key
                                     ~project ~location
                                     ~model_id:model.model_id ()
                                 with
                                 | Error e -> Error (error_of_provider e)
                                 | Ok base ->
                                     Ok
                                       ( base,
                                         join_path base
                                           (Vertex.gemini_path model.model_id)
                                       ))
                             | Vertex_messages -> (
                                 match oauth_only "Anthropic Messages" with
                                 | Error _ as error -> error
                                 | Ok () -> (
                                     match
                                       Vertex.messages_base_url
                                         ?base_url:configured_base ~project
                                         ~location ()
                                     with
                                     | Error e -> Error (error_of_provider e)
                                     | Ok base ->
                                         Ok
                                           ( base,
                                             join_path base
                                               (Vertex.messages_path
                                                  model.model_id) )))
                             | Vertex_mistral -> (

                                 match oauth_only "Mistral" with
                                 | Error _ as error -> error
                                 | Ok () -> (
                                     match
                                       Vertex.mistral_base_url
                                         ?base_url:configured_base ~project
                                         ~location ()
                                     with
                                     | Error e -> Error (error_of_provider e)
                                     | Ok base ->
                                         Ok
                                           ( base,
                                             join_path base
                                               (Vertex.mistral_path
                                                  model.model_id) )))
                             | Vertex_responses -> (
                                 match oauth_only "Responses" with
                                 | Error _ as error -> error
                                 | Ok () -> (
                                     match (configured_base, project) with
                                     | Some base, _ ->
                                         Ok (base, join_path base "/responses")
                                     | None, Some project ->
                                         let base =
                                           Vertex.openapi_base_url ~project
                                             ~location
                                         in
                                         Ok (base, join_path base "/responses")
                                     | None, None ->
                                         Error
                                           (error_of_provider
                                              (Provider_openai.classify
                                                 ~message:
                                                   "Google Vertex requires a \
                                                    project when baseURL is \
                                                    not configured"
                                                 ()))))
                             | Vertex_interactions -> (
                                 let express_key =
                                   match plan with
                                   | Vertex.Express_api_key key -> Some key
                                   | _ -> None
                                 in
                                 match
                                   Vertex.interactions_base_url
                                     ?base_url:configured_base
                                     ?api_key:express_key ~project ~location
                                     ()
                                 with
                                 | Error e -> Error (error_of_provider e)
                                 | Ok base ->
                                     Ok
                                       ( base,
                                         apply_query
                                           (join_path base
                                              Provider_google_inter
                                              .google_path)
                                           [ ("alt", "sse") ] ))
                             | _ -> assert false
                           in
                           match located with
                           | Error _ as error -> error
                           | Ok (base, url) -> (
                               match substitute base with
                               | Error _ as error -> error
                               | Ok base_url ->
                                   finish ~base_url ~url
                                     ~auth:Provider_transport.No_auth
                                     ~auth_source:RP.Configured_settings
                                     ~credential_id:
                                       (Option.map
                                          (fun (entry : Credential.entry) ->
                                            entry.id)
                                          stored)
                                     ~vertex_auth:plan
                                     ~route_headers:
                                       (match route with
                                        | Vertex_interactions -> (
                                            match
                                              RP.generation_string
                                                [ "serviceTier" ] settings
                                                body_overlay
                                            with
                                            | Some tier ->
                                                [
                                                  ( "x-vertex-ai-llm-shared-request-type",
                                                    tier );
                                                ]
                                            | None -> [])
                                        | _ -> [])
                                     ())))))))

(* model-resolver.ts Resolved.credentialID: the active
   connection's credential id when the connection is a stored
   credential; env/configured/keyless/identity resolutions carry
   none. Resolving here mirrors prepare() reading the connection
   on every resolve. *)
let credential_id_of config request =
  match resolve config request with
  | Ok resolved -> resolved.credential_id
  | Error _ -> None

(* ---------- history lowering ---------- *)

let tool_names (request : Session_runner.request) =
  List.concat_map
    (function
      | Message.Assistant { content; _ } ->
          List.filter_map
            (function
              | Message.Tool { id; name; _ } -> Some (id, name) | _ -> None)
            content
      | _ -> [])
    (Compaction.window_history request.history)

let gemini_messages ?paths (request : Session_runner.request) =
  let names = tool_names request in
  List.concat_map
    (function
      | Message.User _ as message -> (
          match RP.user_parts ?paths message with
          | Some parts -> [ Provider_gemini.User_content parts ]
          | None ->
              let text = RP.user_text message in
              if text = "" then [] else [ Provider_gemini.User text ])
      | Message.Synthetic { text; _ } -> [ Provider_gemini.User text ]
        | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
            (match Message.llm_user_text message with
             | Some text -> [ Provider_gemini.User text ]
             | None -> [])
      | Message.System { text; _ } -> [ Provider_gemini.System text ]
      | Message.Assistant { content; model; _ } ->
          RP.reject_compaction ~route:"Gemini" content;
          let text, reasoning, signature, calls, results =
            RP.assistant_parts content
          in
          (* Foreign/unsigned reasoning does not replay as a
             thought signature after a model switch. *)
          let reasoning, signature =
            match signature with
            | Some signature
              when signature <> ""
                   && model.Message.providerID
                      = request.model.Message.providerID ->
                (reasoning, Some signature)
            | _ -> (None, None)
          in
          let local_names =
            List.filter_map
              (function
                | Message.Tool { id; name; _ } -> Some (id, name)
                | _ -> None)
              content
          in
          let assistant =
            if text = "" && reasoning = None && calls = [] then []
            else
              [
                Provider_gemini.Assistant
                  {
                    text;
                    text_signature = None;
                    reasoning;
                    reasoning_signature = signature;
                    tool_calls =
                      List.map
                        (fun (call : Provider_openai.tool_call) ->
                          {
                            Provider_gemini.id = call.id;
                            name = call.name;
                            input = call.input;
                            signature = None;
                          })
                        calls;
                  };
              ]
          in
          assistant
          @ List.map
              (fun (id, content, _is_error, parts) ->
                let name =
                  Option.value
                    (match List.assoc_opt id local_names with
                     | Some _ as name -> name
                     | None -> List.assoc_opt id names)
                    ~default:id
                in
                match parts with
                | Some parts ->
                    Provider_gemini.Tool_result_content
                      { id; name; content = parts }
                | None ->
                    Provider_gemini.Tool_result { id; name; content })
              results
      | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ->
          [])
    (Compaction.window_history request.history)

let bedrock_messages ?paths (request : Session_runner.request) =
  List.concat_map
    (function
      | Message.User _ as message -> (
          match RP.user_parts ?paths message with
          | Some parts -> [ Provider_bedrock.User_content parts ]
          | None ->
              let text = RP.user_text message in
              if text = "" then [] else [ Provider_bedrock.User text ])
      | Message.Synthetic { text; _ } -> [ Provider_bedrock.User text ]
        | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _) as message ->
            (match Message.llm_user_text message with
             | Some text -> [ Provider_bedrock.User text ]
             | None -> [])
      | Message.System { text; _ } -> [ Provider_bedrock.System text ]
      | Message.Assistant { content; model; _ } ->
          RP.reject_compaction ~route:"Bedrock Converse" content;
          let text, reasoning, signature, calls, results =
            RP.assistant_parts content
          in
          let reasoning, signature =
            match signature with
            | Some signature
              when signature <> ""
                   && model.Message.providerID
                      = request.model.Message.providerID ->
                (reasoning, Some signature)
            | _ -> (None, None)
          in
          let assistant =
            if text = "" && reasoning = None && calls = [] then []
            else
              [
                Provider_bedrock.Assistant
                  { text; reasoning; signature; redacted = None; tool_calls = calls };
              ]
          in
          assistant
          @ List.map
              (fun (id, content, is_error, parts) ->
                match parts with
                | Some parts ->
                    Provider_bedrock.Tool_result_content
                      { id; content = parts; is_error }
                | None ->
                    Provider_bedrock.Tool_result
                      { id; content; json = None; is_error })
              results
      | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ->
          [])
    (Compaction.window_history request.history)

let native_field native key field =
  match native with
  | Some fields -> (
      match List.assoc_opt key fields with
      | Some (Message.Object inner) -> List.assoc_opt field inner
      | _ -> None)
  | None -> None

let native_string native key field =
  match native_field native key field with
  | Some (Message.String value) -> Some value
  | _ -> None

let affinity_of config (request : Session_runner.request) =
  match config.RP.parent_session_id with
  | Some parent -> parent
  | None -> (
      match config.RP.fork_session_id with
      | Some fork -> fork
      | None -> request.session_id)

let google_messages ?paths ~metadata_key (request : Session_runner.request) =
  let names = tool_names request in
  List.concat_map
    (function
      | Message.User _ as message -> (
          match RP.user_parts ?paths message with
          | Some parts ->
              [ Provider_google_inter.user_of_canonical parts ]
          | None ->
              let text = RP.user_text message in
              if text = "" then []
              else [ Provider_google_inter.user_text text ])
      | Message.Synthetic { text; _ } ->
          [ Provider_google_inter.user_text text ]
      | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _)
        as message -> (
          match Message.llm_user_text message with
          | Some text -> [ Provider_google_inter.user_text text ]
          | None -> [])
      | Message.System { text; _ } ->
          [ Provider_google_inter.system_text text ]
      | Message.Assistant { content; _ } ->
          RP.reject_compaction ~route:"Google Interactions" content;
          let parts =
            List.filter_map
              (function
                | Message.Text { text; _ } ->
                    if text = "" then None
                    else Some (Provider_google_inter.Text_part text)
                | Message.Reasoning { text; native; _ } ->
                    Some
                      (Provider_google_inter.Reasoning_part
                         {
                           text;
                           signature =
                             native_string native metadata_key
                               "interactionSignature";
                         })
                | Message.Tool { id; name; executed; native; state; _ }
                  when executed <> Some true ->
                    Some
                      (Provider_google_inter.Tool_call_part
                         {
                           id;
                           name;
                           input = RP.tool_input_of_state state;
                           signature =
                             native_string native metadata_key
                               "interactionSignature";
                         })
                | _ -> None)
              content
          in
          let local_names =
            List.filter_map
              (function
                | Message.Tool { id; name; _ } -> Some (id, name)
                | _ -> None)
              content
          in
          let results =
            List.filter_map RP.tool_result_of_content content
          in
          (if parts = [] then []
           else [ Provider_google_inter.Assistant parts ])
          @ List.map
              (fun (id, text, is_error, media_parts) ->
                let name =
                  Option.value
                    (match List.assoc_opt id local_names with
                     | Some _ as name -> name
                     | None -> List.assoc_opt id names)
                    ~default:id
                in
                let result =
                  match media_parts with
                  | Some parts ->
                      Provider_google_inter.Content_result
                        (List.map
                           (function
                             | Ai_core.Content_part.Text text ->
                                 Provider_google_inter.Text_content text
                             | Ai_core.Content_part.Media
                                 { asset; filename; _ } ->
                                 Provider_google_inter.Media_content
                                   (Provider_google_inter.media_of_asset
                                      ?filename asset))
                           parts)
                  | None ->
                      if is_error then
                        Provider_google_inter.Error_result text
                      else Provider_google_inter.Text_result text
                in
                Provider_google_inter.Tool
                  [
                    Provider_google_inter.Tool_result_part
                      {
                        id;
                        name;
                        result;
                        provider_executed = false;
                        native_item = None;
                      };
                  ])
              results
      | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
      | Message.Compaction _ ->
          [])
    (Compaction.window_history request.history)

let venice_messages ?paths (request : Session_runner.request) =
  let system =
    match List.filter (fun text -> text <> "") request.system with
    | [] -> []
    | parts ->
        [
          Provider_zai_venice.Chat_message
            (Provider_openai.System (String.concat "\n" parts));
        ]
  in
  let history =
    List.concat_map
      (function
        | Message.User _ as message -> (
            match RP.user_parts ?paths message with
            | Some parts ->
                [
                  Provider_zai_venice.Chat_message
                    (Provider_openai.User_content parts);
                ]
            | None ->
                let text = RP.user_text message in
                if text = "" then []
                else
                  [
                    Provider_zai_venice.Chat_message
                      (Provider_openai.User text);
                  ])
        | Message.Synthetic { text; _ } ->
            [
              Provider_zai_venice.Chat_message (Provider_openai.User text);
            ]
        | (Message.LocationSwitched _ | Message.Skill _ | Message.Shell _)
          as message -> (
            match Message.llm_user_text message with
            | Some text ->
                [
                  Provider_zai_venice.Chat_message
                    (Provider_openai.User text);
                ]
            | None -> [])
        | Message.System { text; _ } ->
            [
              Provider_zai_venice.Chat_message
                (Provider_openai.System_update text);
            ]
        | Message.Assistant { content; _ } ->
            RP.reject_compaction ~route:"Venice Chat" content;
            let text, reasoning, _signature, calls, results =
              RP.assistant_parts content
            in
            let first_native field =
              List.find_map
                (function
                  | Message.Text { native; _ }
                  | Message.Reasoning { native; _ }
                  | Message.Tool { native; _ } ->
                      native_field native "venice" field
                  | _ -> None)
                content
            in
            let encrypted =
              match first_native "encryptedReasoningContent" with
              | Some (Message.String value) -> Some value
              | _ -> None
            in
            let details = first_native "reasoningDetails" in
            let message_signature =
              match first_native "messageThoughtSignature" with
              | Some (Message.String value) -> Some value
              | _ -> None
            in
            let tool_signatures =
              List.filter_map
                (function
                  | Message.Tool { id; native; _ } ->
                      Some
                        ( id,
                          native_string native "venice" "thoughtSignature"
                        )
                  | _ -> None)
                content
            in
            [
              Provider_zai_venice.Assistant
                {
                  text;
                  reasoning;
                  encrypted_reasoning = encrypted;
                  reasoning_details = details;
                  message_signature;
                  tool_calls =
                    List.map
                      (fun (call : Provider_openai.tool_call) ->
                        ( call,
                          Option.value
                            (List.assoc_opt call.id tool_signatures)
                            ~default:None ))
                      calls;
                };
            ]
            @ List.map
                (fun (id, text, _is_error, parts) ->
                  Provider_zai_venice.Chat_message
                    (match parts with
                     | Some parts ->
                         Provider_openai.Tool_result_content
                           { id; content = parts }
                     | None ->
                         Provider_openai.Tool_result { id; content = text }))
                results
        | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
        | Message.Compaction _ ->
            [])
      (Compaction.window_history request.history)
  in
  system @ history

(* Cloudflare Chat replay: requireAssistantContent turns a null
   assistant content into "", and reasoning_details / the observed
   reasoning field replay from native metadata (openai-chat.ts). *)
let cloudflare_chat_body ~provider_id ~require_content
    (request : Session_runner.request) body =
  let replay =
    List.filter_map
      (function
        | Message.Assistant { content; _ } ->
            let details =
              List.find_map
                (function
                  | Message.Reasoning { native; _ } ->
                      native_field native provider_id "reasoningDetails"
                  | _ -> None)
                content
            in
            let field =
              List.find_map
                (function
                  | Message.Reasoning { native; _ } ->
                      native_string native provider_id "reasoningField"
                  | _ -> None)
                content
            in
            let opaque =
              List.find_map
                (function
                  | Message.Reasoning { native; _ } ->
                      native_string native provider_id "reasoningOpaque"
                  | _ -> None)
                content
            in
            if details = None && field = None && opaque = None then None
            else Some (details, field, opaque)
        | _ -> None)
      (Compaction.window_history request.history)
  in
  let queue = ref replay in
  match body with
  | Message.Object fields -> (
      match List.assoc_opt "messages" fields with
      | Some (Message.Array messages) ->
          let messages =
            List.map
              (fun message ->
                match message with
                | Message.Object mfields
                  when List.assoc_opt "role" mfields
                       = Some (Message.String "assistant") ->
                    let mfields =
                      if
                        require_content
                        && (List.assoc_opt "content" mfields = Some Message.Null
                            || List.assoc_opt "content" mfields = None)
                      then
                        ("content", Message.String "")
                        :: List.remove_assoc "content" mfields
                      else mfields
                    in
                    let mfields =
                      match !queue with
                      | [] -> mfields
                      | (details, field, opaque) :: rest ->
                          queue := rest;
                          let mfields =
                            match details with
                            | Some details ->
                                ("reasoning_details", details)
                                :: List.remove_assoc "reasoning_details"
                                     mfields
                            | None -> mfields
                          in
                          (match (field, opaque) with
                           | Some field, Some opaque ->
                               (field, Message.String opaque)
                               :: List.remove_assoc field mfields
                           | _ -> mfields)
                    in
                    Message.Object mfields
                | other -> other)
              messages
          in
          Message.Object
            (("messages", Message.Array messages)
             :: List.remove_assoc "messages" fields)
      | _ -> body)
  | body -> body

(* ---------- request construction ---------- *)

let remove_fields names = function
  | Message.Object fields ->
      Message.Object
        (List.filter (fun (name, _) -> not (List.mem name names)) fields)
  | body -> body

let set_field name value body =
  match remove_fields [ name ] body with
  | Message.Object fields -> Message.Object (fields @ [ (name, value) ])
  | body -> body

let effort_of resolved settings overlay =
  match
    RP.generation_string [ "reasoningEffort"; "reasoning_effort"; "effort" ]
      settings overlay
  with
  | Some _ as value -> value
  | None -> (
      match resolved.variant with
      | Some variant
        when List.mem variant.id
               [ "none"; "minimal"; "low"; "medium"; "high"; "xhigh"; "max" ] ->
          Some variant.id
      | _ -> None)

(* Hosted tool declarations from settings/body: a hostedTools array,
   or tools entries whose type is not function. *)
let hosted_declarations settings overlay =
  let from json =
    match RP.json_field "hostedTools" json with
    | Some (Json.Array items) -> List.map RP.message_json_of_json items
    | _ -> (
        match RP.json_field "tools" json with
        | Some (Json.Array items) ->
            items
            |> List.filter (fun item ->
                   RP.json_string_field "type" (Some item) <> Some "function")
            |> List.map RP.message_json_of_json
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
                                 RP.json_string_field "type" (Some item)
                                 = Some "function")
                               items) )
                    | _ -> (name, value)
                  else (name, value))))
  | other -> other

(* plugin/verbosity.ts hook: known OpenAI Responses models default
   textVerbosity low unless options/settings/variant set it. *)
let text_verbosity_of resolved settings overlay =
  match
    RP.generation_string [ "textVerbosity"; "verbosity" ] settings overlay
  with
  | Some _ as value -> value
  | None ->
      Verbosity.default ~package:resolved.package
        ~model_id:resolved.model.model_id ~options:overlay ~settings
        ~variant_settings:
          (Option.bind resolved.variant (fun v -> v.settings))

let venice_options_of settings overlay =
  let native =
    RP.native_json settings overlay Provider_zai_venice.venice_native_keys
  in
  let field name = Provider_openai.field name native in
  let string name = Provider_openai.string_field name native in
  let bool name =
    match field name with Some (Message.Bool value) -> Some value | _ -> None
  in
  let int name =
    match field name with Some (Message.Int value) -> Some value | _ -> None
  in
  let float name =
    match field name with
    | Some (Message.Float value) -> Some value
    | Some (Message.Int value) -> Some (float_of_int value)
    | _ -> None
  in
  let parameters =
    match field "veniceParameters" with
    | Some (Message.Object _ as params) ->
        let pstring name = Provider_openai.string_field name params in
        let pbool name =
          match Provider_openai.field name params with
          | Some (Message.Bool value) -> Some value
          | _ -> None
        in
        {
          Provider_zai_venice.enable_web_search =
            (match pstring "enableWebSearch" with
             | Some _ as value -> value
             | None -> pstring "enable_web_search");
          enable_web_scraping =
            (match pbool "enableWebScraping" with
             | Some _ as value -> value
             | None -> pbool "enable_web_scraping");
          enable_web_citations =
            (match pbool "enableWebCitations" with
             | Some _ as value -> value
             | None -> pbool "enable_web_citations");
          enable_x_search =
            (match pbool "enableXSearch" with
             | Some _ as value -> value
             | None -> pbool "enable_x_search");
          strip_thinking_response =
            (match pbool "stripThinkingResponse" with
             | Some _ as value -> value
             | None -> pbool "strip_thinking_response");
          disable_thinking =
            (match pbool "disableThinking" with
             | Some _ as value -> value
             | None -> pbool "disable_thinking");
          include_venice_system_prompt =
            (match pbool "includeVeniceSystemPrompt" with
             | Some _ as value -> value
             | None -> pbool "include_venice_system_prompt");
          character_slug =
            (match pstring "characterSlug" with
             | Some _ as value -> value
             | None -> pstring "character_slug");
          include_search_results_in_stream =
            (match pbool "includeSearchResultsInStream" with
             | Some _ as value -> value
             | None -> pbool "include_search_results_in_stream");
          return_search_results_as_documents =
            (match pbool "returnSearchResultsAsDocuments" with
             | Some _ as value -> value
             | None -> pbool "return_search_results_as_documents");
        }
    | _ -> Provider_zai_venice.empty_venice_parameters
  in
  let reasoning =
    match field "reasoning" with
    | Some (Message.Object _ as value) ->
        Some
          {
            Provider_zai_venice.effort =
              Provider_openai.string_field "effort" value;
            enabled =
              (match Provider_openai.field "enabled" value with
               | Some (Message.Bool enabled) -> Some enabled
               | _ -> None);
            summary = Provider_openai.string_field "summary" value;
          }
    | _ -> None
  in
  {
    Provider_zai_venice.reasoning_effort = string "reasoningEffort";
    reasoning;
    parameters;
    prompt_cache_key = string "promptCacheKey";
    prompt_cache_retention = string "promptCacheRetention";
    parallel_tool_calls = bool "parallelToolCalls";
    max_completion_tokens = int "maxCompletionTokens";
    max_tokens = int "maxTokens";
    min_p = float "minP";
    repetition_penalty = float "repetitionPenalty";
    stop_token_ids =
      (match field "stopTokenIds" with
       | Some (Message.Array values) ->
           Some
             (List.filter_map
                (function Message.Int value -> Some value | _ -> None)
                values)
       | _ -> None);
    logprobs = bool "logprobs";
    top_logprobs = int "topLogprobs";
    max_temp = float "maxTemp";
    min_temp = float "minTemp";
    response_format = field "responseFormat";
    user = string "user";
  }

let google_options_of resolved settings overlay =
  let safety =
    let from json =
      match RP.json_field "safetySettings" json with
      | Some (Json.Array items) ->
          Some
            (List.filter_map
               (fun item ->
                 match
                   ( RP.json_string_field "category" (Some item),
                     RP.json_string_field "threshold" (Some item) )
                 with
                 | Some category, Some threshold -> Some (category, threshold)
                 | _ -> None)
               items)
      | Some (Json.Object fields) ->
          Some
            (List.filter_map
               (fun (category, value) ->
                 match value with
                 | Json.String threshold -> Some (category, threshold)
                 | _ -> None)
               fields)
      | _ -> None
    in
    match from overlay with Some _ as value -> value | None -> from settings
  in
  {
    Provider_google_inter.previous_interaction_id =
      RP.generation_string [ "previousInteractionId" ] settings overlay;
    store =
      RP.first_some
        [ RP.json_bool_field "store" overlay;
          RP.json_bool_field "store" settings ];
    thinking_level =
      (match
         RP.generation_string [ "thinkingLevel" ] settings overlay
       with
       | Some _ as level -> level
       | None -> (
           match effort_of resolved settings overlay with
           | Some (("minimal" | "low" | "medium" | "high") as level) ->
               Some level
           | _ -> None));
    thinking_summaries =
      RP.generation_string [ "thinkingSummaries" ] settings overlay;
    service_tier = RP.generation_string [ "serviceTier" ] settings overlay;
    safety_settings = safety;
  }

let strip_overlay_keys overlay keys =
  match overlay with
  | Some (Json.Object fields) ->
      Some
        (Json.Object
           (List.filter (fun (name, _) -> not (List.mem name keys)) fields))
  | other -> other

let body_of config (request : Session_runner.request) resolved =
  let settings = resolved.settings in
  let overlay = resolved.body_overlay in
  let max_tokens =
    RP.apply_output_cap ~cap:config.RP.output_cap
      (match
         RP.generation_int [ "maxTokens"; "max_tokens"; "maxOutputTokens" ]
           settings overlay
       with
       | Some value when value > 0 -> Some value
       | _ ->
           if config.RP.request_kind = "title"
              || config.RP.request_kind = "generate"
           then None
           else
             Some
               (RP.fitted_output_limit ~kind:config.RP.request_kind
                  ~tools:
                    (if resolved.model.capabilities.tools then config.RP.tools
                     else [])
                  resolved.model request))
  in
  let temperature =
    if resolved.model.capabilities.temperature = Some false then None
    else RP.generation_float [ "temperature" ] settings overlay
  in
  let tools =
    if resolved.model.capabilities.tools then
      Provider3_wire.project_tools
        ?sanitizer:(Provider3_wire.sanitizer_of_settings settings)
        ?protocol_sanitizer:
          (match resolved.route with
           | Gemini | Vertex_gemini -> Some "gemini"
           | _ ->
               if
                 List.mem resolved.model.provider_id
                   [ "moonshotai"; "moonshotai-cn"; "kimi-for-coding" ]
               then Some "moonshot"
               else None)
        ~model_id:resolved.model.model_id config.RP.tools
    else []
  in
  let top_p = RP.generation_float [ "topP"; "top_p" ] settings overlay in
  let paths = config.RP.attachment_paths request.history in
  let hosted_decls = hosted_declarations settings overlay in
  (if
     (resolved.route = Google_interactions
      || resolved.route = Vertex_interactions)
     && hosted_decls <> []
   then failwith "Google Interactions hosted tools are not supported");
  let hosted_tools =
    Provider3_wire.validate_hosted
      ~kind:
        (match resolved.route with
         | Openai_responses | Cloudflare_gateway_responses ->
             Provider3_wire.Hosted_responses
         | Vertex_responses | Bedrock_mantle_responses | Venice_responses ->
             Provider3_wire.Hosted_open_responses
         | Venice_chat | Cloudflare_workers_chat | Cloudflare_gateway_chat ->
             Provider3_wire.Hosted_chat
         | Cloudflare_gateway_messages -> Provider3_wire.Hosted_anthropic
         | Google_interactions | Vertex_interactions ->
             Provider3_wire.Hosted_chat
         | Alibaba_responses -> Provider3_wire.Hosted_alibaba_responses
         | Meta_responses -> Provider3_wire.Hosted_meta_responses
         | Meta_messages -> Provider3_wire.Hosted_meta_messages
         | Gemini | Vertex_gemini -> Provider3_wire.Hosted_gemini
         | Bedrock_converse -> Provider3_wire.Hosted_bedrock
         | Bedrock_mantle_messages | Vertex_messages ->
             Provider3_wire.Hosted_anthropic
         | Vertex_mistral -> Provider3_wire.Hosted_mistral
         | Bedrock_mantle_chat -> Provider3_wire.Hosted_chat)
      ~model_id:resolved.model.model_id
      ?sanitizer:(Provider3_wire.sanitizer_of_settings settings)
      hosted_decls
  in
  let hosted_items = RP.hosted_items request in
  let hosted_ids =
    List.filter_map
      (function
        | Message.Object fields -> (
            match List.assoc_opt "id" fields with
            | Some (Message.String id) -> Some id
            | _ -> None)
        | _ -> None)
      hosted_items
  in
  let async_enabled =
    Ai_async_tools.async_enabled_for_catalog
      ~catalog_async:resolved.model.capabilities.tools_async
      ~protocol_async_tools:
        (match resolved.route with
         | Openai_responses | Vertex_responses | Bedrock_mantle_responses
         | Alibaba_responses | Meta_responses | Venice_responses
         | Cloudflare_gateway_responses -> true
         | _ -> false)
      ~provider:resolved.model.provider_id
      ~model_id:resolved.model.model_id ~settings
  in
  let body =
    match resolved.route with
    | Openai_responses | Vertex_responses | Bedrock_mantle_responses
    | Venice_responses | Cloudflare_gateway_responses ->
        let native = Provider3_wire.responses_native settings overlay in
        let keep_effort_markers, frozen_effort =
          Provider3_wire.effort_plan
            ~protocol:
              (match resolved.route with
               | Openai_responses | Cloudflare_gateway_responses ->
                   Effort_updates.Openai_responses
               | _ -> Effort_updates.Open_responses)
            ~model_id:resolved.model.model_id
            ?updates_override:
              (Provider3_wire.effort_override resolved.model settings)
            ?context_management:
              (if native.context_management = [] then None
               else
                 Some
                   (Message.Array
                      (List.map
                         (fun threshold ->
                           Message.Object
                             (Provider_responses.opt_int_field
                                "compact_threshold" threshold
                                [
                                  ( "type",
                                    Message.String "compaction" );
                                ]))
                         native.context_management)))
            ?reasoning_mode:native.reasoning_mode
            ?body_reasoning_mode:
              (Provider3_wire.body_reasoning_mode overlay)
            ~persistent_reasoning:native.persistent_requested
            ~current:(effort_of resolved settings overlay) request.history
            request.model
        in
        (if
           native.persistent_deadline <> None
           && RP.generation_string [ "truncation" ] settings overlay
              = Some "auto"
         then
           failwith
             "OpenAI persistent reasoning requires truncation: \
              \"disabled\"");
        let options =
          {
            Provider_responses.default_options with
            (* statelessResponses default: store false +
               include reasoning.encrypted_content, unless settings
               or overlay explicitly override. *)
            store =
              Some
                (Option.value
                   (RP.first_some
                      [ RP.json_bool_field "store" overlay;
                        RP.json_bool_field "store" settings ])
                   ~default:false);
            metadata = RP.metadata_pairs settings overlay;
            safety_identifier =
              RP.generation_string [ "safetyIdentifier" ] settings overlay;
            include_obfuscation =
              (match RP.json_field "streamOptions" overlay with
               | Some json -> RP.json_bool_field "includeObfuscation" (Some json)
               | None -> (
                   match RP.json_field "streamOptions" settings with
                   | Some json ->
                       RP.json_bool_field "includeObfuscation" (Some json)
                   | None -> None));
            top_logprobs =
              RP.generation_int [ "topLogprobs" ] settings overlay;
            include_ =
              Some
                (Option.value
                   (RP.string_list_field "include" settings overlay)
                   ~default:[ "reasoning.encrypted_content" ]);
            reasoning_effort = frozen_effort;
            reasoning_summary =
              RP.generation_string [ "reasoningSummary" ] settings overlay;
            text_verbosity = text_verbosity_of resolved settings overlay;
            service_tier =
              RP.generation_string [ "serviceTier" ] settings overlay;
            truncation =
              RP.generation_string [ "truncation" ] settings overlay;
            max_tool_calls =
              RP.generation_int [ "maxToolCalls" ] settings overlay;
            parallel_tool_calls =
              RP.first_some
                [ RP.json_bool_field "parallelToolCalls" overlay;
                  RP.json_bool_field "parallelToolCalls" settings ];
          }
        in
        Provider_responses.body
          {
            (Provider_responses.default_request
               ~provider:resolved.model.provider_id
               ~model:resolved.wire_model_id
               (RP.openai_messages ?paths ~exclude_result_ids:hosted_ids
                  ~keep_effort_markers ~async_enabled request))
            with
            Provider_responses.tools;
            max_output_tokens = max_tokens;
            temperature;
            top_p;
            presence_penalty =
              RP.generation_float
                [ "presencePenalty"; "presence_penalty" ]
                settings overlay;
            frequency_penalty =
              RP.generation_float
                [ "frequencyPenalty"; "frequency_penalty" ]
                settings overlay;
            prompt_cache_key =
              RP.responses_prompt_cache_key config request
                ~provider_id:resolved.model.provider_id
                ~package:resolved.package ~settings;
            reasoning_mode = native.reasoning_mode;
            reasoning_context = native.reasoning_context;
            context_management = native.context_management;
            persistent_deadline = native.persistent_deadline;
            hosted_tools;
            hosted_items;
            (* Generic Open Responses adapters (Vertex/Bedrock
               Mantle) have no nativeTool: provider-native tool
               definitions reject instead of lowering. *)
            native_tool_key =
              (match resolved.route with
               | Vertex_responses | Bedrock_mantle_responses
               | Venice_responses ->
                   None
               | _ -> (
                   match resolved.model.provider_id with
                   | "alibaba" -> Some "alibaba"
                   | "meta" -> Some "meta"
                   | _ -> Some "openai"));
            freeform_formats =
              Option.value resolved.model.capabilities.tools_freeform
                ~default:[];
            tool_updates = resolved.model.capabilities.tools_updates;
            tool_update_extension =
              List.mem resolved.model.provider_id
                [ "openai"; "azure"; "opencode"; "cloudflare-ai-gateway" ];
            options;
          }
    | Gemini | Vertex_gemini ->
        let thinking_config =
          let budget =
            RP.generation_int [ "thinkingBudget" ] settings overlay
          in
          let level =
            match
              RP.generation_string [ "thinkingLevel" ] settings overlay
            with
            | Some _ as level -> level
            | None -> (
                match effort_of resolved settings overlay with
                | Some ("minimal" | "low" | "medium" | "high" as level) ->
                    Some level
                | _ -> None)
          in
          if budget = None && level = None then None
          else
            Some
              {
                Provider_gemini.thinking_budget = budget;
                include_thoughts = Some true;
                thinking_level = level;
              }
        in
        Provider_gemini.body
          {
            (Provider_gemini.default_request
               ~provider:resolved.model.provider_id
               ~model:resolved.model.model_id (gemini_messages ?paths request))
            with
            Provider_gemini.system =
              List.filter (fun text -> text <> "") request.system;
            tools;
            max_tokens;
            temperature;
            top_p;
            top_k = RP.generation_int [ "topK"; "top_k" ] settings overlay;
            frequency_penalty =
              RP.generation_float
                [ "frequencyPenalty"; "frequency_penalty" ]
                settings overlay;
            presence_penalty =
              RP.generation_float
                [ "presencePenalty"; "presence_penalty" ]
                settings overlay;
            seed = RP.generation_int [ "seed" ] settings overlay;
            stop = RP.generation_stop settings overlay;
            options =
              {
                Provider_gemini.default_options with
                cached_content =
                  RP.generation_string [ "cachedContent" ] settings overlay;
                service_tier =
                  RP.generation_string [ "serviceTier" ] settings overlay;
                thinking_config;
              };
          }
    | Bedrock_converse ->
        let thinking =
          match RP.generation_int [ "thinkingBudget" ] settings overlay with
          | Some budget -> Some (Provider_bedrock.Thinking_enabled budget)
          | None -> None
        in
        Provider_bedrock.body
          {
            (Provider_bedrock.default_request ~model:resolved.model.model_id
               (bedrock_messages ?paths request))
            with
            Provider_bedrock.system = RP.anthropic_system request;
            cache = RP.cache_policy_of_settings settings;
            cache_explicit = RP.cache_explicit_of_settings settings;
            tools;
            max_tokens;
            temperature;
            top_p;
            top_k = RP.generation_int [ "topK"; "top_k" ] settings overlay;
            stop_sequences = RP.generation_stop settings overlay;
            options =
              {
                Provider_bedrock.default_options with
                thinking;
                block_binding_capability =
                  resolved.model.capabilities.reasoning_block_binding;
                body_thinking_type =
                  (match overlay with
                   | Some (Json.Object fields) -> (
                       match Json.find "additionalModelRequestFields"
                               (Json.Object fields) with
                       | Some fields -> (
                           match Json.find "thinking" fields with
                           | Some thinking ->
                               RP.json_string_field "type" (Some thinking)
                           | None -> None)
                       | None -> None)
                   | _ -> None);
                effort = effort_of resolved settings overlay;
                service_tier =
                  RP.generation_string [ "serviceTier" ] settings overlay;
              };
          }
    | Bedrock_mantle_chat ->
        Provider_openai.body
          {
            (Provider_openai.default_request
               ~provider:resolved.model.provider_id
               ~model:resolved.model.model_id
               (RP.openai_messages ?paths request))
            with
            Provider_openai.base_url = resolved.base_url;
            tools;
            max_tokens;
            temperature;
            top_p;
            seed = RP.generation_int [ "seed" ] settings overlay;
            stop = RP.generation_stop settings overlay;
            reasoning_effort = effort_of resolved settings overlay;
            (* Mantle Chat is OpenAIChat without an affinity
               capability: only compatibility opt-in sends the key. *)
            prompt_cache_key =
              RP.chat_prompt_cache_key config request
                ~provider_id:resolved.model.provider_id
                ~package:resolved.package ~settings;
            freeform_formats =
              Option.value resolved.model.capabilities.tools_freeform
                ~default:[];
          }
    | Bedrock_mantle_messages ->
        let keep_effort_markers, frozen_effort =
          Provider3_wire.effort_plan
            ~protocol:Effort_updates.Mantle_messages
            ~model_id:resolved.model.model_id
            ?updates_override:
              (Provider3_wire.effort_override resolved.model settings)
            ~current:(effort_of resolved settings overlay) request.history
            request.model
        in
        Provider_anthropic.body
          {
            (Provider_anthropic.default_request
               ~model:resolved.model.model_id
               (RP.anthropic_messages ?paths ~keep_effort_markers request))
            with
            Provider_anthropic.system = RP.anthropic_system request;
            cache = RP.cache_policy_of_settings settings;
            cache_explicit = RP.cache_explicit_of_settings settings;
            tools;
            max_tokens;
            temperature;
            top_p;
            top_k = RP.generation_int [ "topK"; "top_k" ] settings overlay;
            stop_sequences = RP.generation_stop settings overlay;
            output_effort = frozen_effort;
            block_binding_capability =
              resolved.model.capabilities.reasoning_block_binding;
          }
    | Alibaba_responses ->
        let keep_effort_markers, frozen_effort =
          Provider3_wire.effort_plan ~protocol:Effort_updates.Open_responses
            ~model_id:resolved.model.model_id
            ?updates_override:
              (Provider3_wire.effort_override resolved.model settings)
            ~current:(effort_of resolved settings overlay) request.history
            request.model
        in
        let hosted =
          hosted_tools
          |> List.filter_map (fun tool ->
                 match Provider_openai.string_field "type" tool with
                 | Some "web_search" -> Some Provider_alibaba.Web_search
                 | Some "web_extractor" ->
                     Some Provider_alibaba.Web_extractor
                 | Some "code_interpreter" ->
                     Some Provider_alibaba.Code_interpreter
                 | _ -> None)
        in
        let base =
          {
            (Provider_responses.default_request
               ~provider:resolved.model.provider_id
               ~model:resolved.model.model_id
               (RP.openai_messages ?paths ~exclude_result_ids:hosted_ids
                  ~keep_effort_markers request))
            with
            Provider_responses.tools;
            max_output_tokens = max_tokens;
            temperature;
            top_p;
            (* alibaba-responses.ts extends OpenResponses, whose
               lowerGeneration sends the affinity key. *)
            prompt_cache_key =
              RP.responses_prompt_cache_key config request
                ~provider_id:resolved.model.provider_id
                ~package:resolved.package ~settings;
            hosted_items;
            freeform_formats =
              Option.value resolved.model.capabilities.tools_freeform
                ~default:[];
            options =
              {
                Provider_responses.default_options with
                store = Some false;
                include_ = Some [ "reasoning.encrypted_content" ];
                reasoning_effort = frozen_effort;
              };
          }
        in
        (match
           Provider_alibaba.responses_body
             {
               Provider_alibaba.base;
               hosted_tools = hosted;
               hosted_items = [];
               native =
                 RP.native_json settings overlay
                   [
                     "reasoningEffort"; "enableThinking"; "store";
                     "previousResponseId"; "conversation";
                   ];
             }
         with
         | Ok body -> body
         | Error error -> failwith error.message)
    | Meta_responses ->
        let keep_effort_markers, frozen_effort =
          Provider3_wire.effort_plan ~protocol:Effort_updates.Open_responses
            ~model_id:resolved.model.model_id
            ?updates_override:
              (Provider3_wire.effort_override resolved.model settings)
            ~current:(effort_of resolved settings overlay) request.history
            request.model
        in
        let base =
          {
            (Provider_responses.default_request
               ~provider:resolved.model.provider_id
               ~model:resolved.model.model_id
               (RP.openai_messages ?paths ~exclude_result_ids:hosted_ids
                  ~keep_effort_markers ~async_enabled request))
            with
            Provider_responses.max_output_tokens = max_tokens;
            temperature;
            top_p;
            presence_penalty =
              RP.generation_float
                [ "presencePenalty"; "presence_penalty" ]
                settings overlay;
            frequency_penalty =
              RP.generation_float
                [ "frequencyPenalty"; "frequency_penalty" ]
                settings overlay;
            prompt_cache_key =
              RP.responses_prompt_cache_key config request
                ~provider_id:resolved.model.provider_id
                ~package:resolved.package ~settings;
            hosted_tools;
            hosted_items;
            native_tool_key = Some Provider_meta.metadata_key;
            freeform_formats =
              Option.value resolved.model.capabilities.tools_freeform
                ~default:[];
            options =
              {
                Provider_responses.default_options with
                store =
                  RP.first_some
                    [ RP.json_bool_field "store" overlay;
                      RP.json_bool_field "store" settings ];
                include_ = RP.string_list_field "include" settings overlay;
                reasoning_effort = frozen_effort;
                reasoning_summary =
                  RP.generation_string [ "reasoningSummary" ] settings overlay;
                text_verbosity =
                  text_verbosity_of resolved settings overlay;
                service_tier =
                  RP.generation_string [ "serviceTier" ] settings overlay;
                truncation =
                  RP.generation_string [ "truncation" ] settings overlay;
                parallel_tool_calls =
                  RP.first_some
                    [ RP.json_bool_field "parallelToolCalls" overlay;
                      RP.json_bool_field "parallelToolCalls" settings ];
              };
          }
        in
        (match
           Provider_meta.responses_body base
             (List.map Provider_meta.function_tool tools)
         with
         | Ok body -> body
         | Error error -> failwith error.message)
    | Meta_messages ->
        let keep_effort_markers, frozen_effort =
          Provider3_wire.effort_plan
            ~protocol:Effort_updates.Wrapped_messages
            ~model_id:resolved.model.model_id
            ?updates_override:
              (Provider3_wire.effort_override resolved.model settings)
            ~current:(effort_of resolved settings overlay) request.history
            request.model
        in
        (match
           Provider_meta.messages_body ?effort:frozen_effort
             {
               (Provider_anthropic.default_request
                  ~provider:Provider_meta.provider_id
                  ~model:resolved.model.model_id
                  (RP.anthropic_messages ?paths ~keep_effort_markers
                     ~metadata_key:Provider_meta.metadata_key request))
               with
               Provider_anthropic.system = RP.anthropic_system request;
               cache = RP.cache_policy_of_settings settings;
               cache_explicit = RP.cache_explicit_of_settings settings;
               max_tokens;
               temperature;
               top_p;
               top_k = RP.generation_int [ "topK"; "top_k" ] settings overlay;
               stop_sequences = RP.generation_stop settings overlay;
             }
             (List.map Provider_meta.function_tool tools)
         with
         | Ok body -> body
         | Error error -> failwith error.message)
    | Vertex_mistral -> (
        match
          Vertex.mistral_body
            {
              (Provider_mistral.default_request
                 ~provider:resolved.model.provider_id
                 ~model:resolved.model.model_id
                 (RP.mistral_messages ?paths request))
              with
              Provider_mistral.system =
                List.filter (fun text -> text <> "") request.system;
              tools;
              max_tokens;
              temperature;
              top_p;
              frequency_penalty =
                RP.generation_float
                  [ "frequencyPenalty"; "frequency_penalty" ]
                  settings overlay;
              presence_penalty =
                RP.generation_float
                  [ "presencePenalty"; "presence_penalty" ]
                  settings overlay;
              seed = RP.generation_int [ "seed" ] settings overlay;
              stop = RP.generation_stop settings overlay;
            }
        with
        | Ok body -> body
        | Error error -> failwith error.message)
    | Vertex_messages ->
        let keep_effort_markers, frozen_effort =
          Provider3_wire.effort_plan
            ~protocol:Effort_updates.Anthropic_messages
            ~model_id:resolved.model.model_id
            ?updates_override:
              (Provider3_wire.effort_override resolved.model settings)
            ~current:(effort_of resolved settings overlay) request.history
            request.model
        in
        Vertex.messages_body
          {
            (Provider_anthropic.default_request
               ~model:resolved.model.model_id
               (RP.anthropic_messages ?paths ~keep_effort_markers request))
            with
            Provider_anthropic.system = RP.anthropic_system request;
            cache = RP.cache_policy_of_settings settings;
            cache_explicit = RP.cache_explicit_of_settings settings;
            tools;
            max_tokens;
            temperature;
            top_p;
            top_k = RP.generation_int [ "topK"; "top_k" ] settings overlay;
            stop_sequences = RP.generation_stop settings overlay;
            output_effort = frozen_effort;
            block_binding_capability =
              resolved.model.capabilities.reasoning_block_binding;
          }
    | Google_interactions | Vertex_interactions -> (
        let metadata_key =
          if resolved.route = Vertex_interactions then "vertex" else "google"
        in
        match
          Provider_google_inter.google_body
            {
              (Provider_google_inter.default_google_request
                 ~provider:resolved.model.provider_id
                 ~model:resolved.wire_model_id
                 (google_messages ?paths ~metadata_key request))
              with
              Provider_google_inter.system =
                List.filter (fun text -> text <> "") request.system;
              tools =
                List.map
                  (fun (tool : Provider_openai.tool) ->
                    Provider_google_inter.tool ?native:tool.native
                      ~name:tool.name ~description:tool.description
                      tool.input_schema)
                  tools;
              max_tokens;
              temperature;
              top_p;
              top_k = RP.generation_int [ "topK"; "top_k" ] settings overlay;
              frequency_penalty =
                RP.generation_float
                  [ "frequencyPenalty"; "frequency_penalty" ]
                  settings overlay;
              presence_penalty =
                RP.generation_float
                  [ "presencePenalty"; "presence_penalty" ]
                  settings overlay;
              seed = RP.generation_int [ "seed" ] settings overlay;
              stop = RP.generation_stop settings overlay;
              system_updates =
                resolved.model.capabilities.system_updates = Some true;
              options = google_options_of resolved settings overlay;
            }
        with
        | Ok body -> body
        | Error error -> failwith error.message)
    | Venice_chat ->
        let options = venice_options_of settings overlay in
        (* venice-chat.ts: options.promptCacheKey, else the chat
           body's clamped affinity key, unless sendsPromptCacheKey
           is off (cache none or affinity explicitly false). *)
        let cache_none =
          RP.cache_none_of settings
          || RP.prompt_cache_affinity
               ~provider_id:resolved.model.provider_id
               ~package:resolved.package ~settings
             = Some false
        in
        Provider_zai_venice.venice_body ~options
          ~affinity:
            (RP.prompt_cache_key (RP.request_affinity config request))
          ~cache_none
          ?top_k:(RP.generation_int [ "topK"; "top_k" ] settings overlay)
          {
            (Provider_openai.default_request
               ~provider:resolved.model.provider_id
               ~model:resolved.wire_model_id
               (RP.openai_messages ?paths request))
            with
            Provider_openai.base_url = resolved.base_url;
            tools;
            max_tokens;
            temperature;
            top_p;
            frequency_penalty =
              RP.generation_float
                [ "frequencyPenalty"; "frequency_penalty" ]
                settings overlay;
            presence_penalty =
              RP.generation_float
                [ "presencePenalty"; "presence_penalty" ]
                settings overlay;
            seed = RP.generation_int [ "seed" ] settings overlay;
            stop = RP.generation_stop settings overlay;
            reasoning_effort = effort_of resolved settings overlay;
            parallel_tool_calls =
              RP.first_some
                [ RP.json_bool_field "parallelToolCalls" overlay;
                  RP.json_bool_field "parallelToolCalls" settings ];
            metadata = RP.metadata_pairs settings overlay;
            safety_identifier =
              RP.generation_string [ "safetyIdentifier" ] settings overlay;
            freeform_formats =
              Option.value resolved.model.capabilities.tools_freeform
                ~default:[];
          }
          (venice_messages ?paths request)
    | Cloudflare_workers_chat | Cloudflare_gateway_chat ->
        let body =
          Provider_openai.body
            {
              (Provider_openai.default_request
                 ~provider:resolved.model.provider_id
                 ~model:resolved.wire_model_id
                 (RP.openai_messages ?paths request))
              with
              Provider_openai.base_url = resolved.base_url;
              tools;
              max_tokens;
              temperature;
              top_p;
              frequency_penalty =
                RP.generation_float
                  [ "frequencyPenalty"; "frequency_penalty" ]
                  settings overlay;
              presence_penalty =
                RP.generation_float
                  [ "presencePenalty"; "presence_penalty" ]
                  settings overlay;
              seed = RP.generation_int [ "seed" ] settings overlay;
              stop = RP.generation_stop settings overlay;
              reasoning_effort = effort_of resolved settings overlay;
              service_tier =
                RP.generation_string [ "serviceTier" ] settings overlay;
              parallel_tool_calls =
                RP.first_some
                  [ RP.json_bool_field "parallelToolCalls" overlay;
                    RP.json_bool_field "parallelToolCalls" settings ];
              metadata = RP.metadata_pairs settings overlay;
              safety_identifier =
                RP.generation_string [ "safetyIdentifier" ] settings overlay;
              verbosity = text_verbosity_of resolved settings overlay;
              (* Cloudflare chat is OpenAIChat without an affinity
                 capability: only compatibility opt-in sends it. *)
              prompt_cache_key =
                RP.chat_prompt_cache_key config request
                  ~provider_id:resolved.model.provider_id
                  ~package:resolved.package ~settings;
              freeform_formats =
                Option.value resolved.model.capabilities.tools_freeform
                  ~default:[];
            }
        in
        cloudflare_chat_body ~provider_id:resolved.model.provider_id
          ~require_content:resolved.require_assistant_content request body
    | Cloudflare_gateway_messages ->
        let keep_effort_markers, frozen_effort =
          Provider3_wire.effort_plan
            ~protocol:Effort_updates.Anthropic_messages
            ~model_id:resolved.model.model_id
            ?updates_override:
              (Provider3_wire.effort_override resolved.model settings)
            ~current:(effort_of resolved settings overlay) request.history
            request.model
        in
        Provider_anthropic.body
          {
            (Provider_anthropic.default_request
               ~provider:resolved.model.provider_id
               ~model:resolved.wire_model_id
               (RP.anthropic_messages ?paths ~keep_effort_markers
                  ~metadata_key:"cloudflare-ai-gateway" request))
            with
            Provider_anthropic.system = RP.anthropic_system request;
            cache = RP.cache_policy_of_settings settings;
            cache_explicit = RP.cache_explicit_of_settings settings;
            tools;
            max_tokens;
            temperature;
            top_p;
            top_k = RP.generation_int [ "topK"; "top_k" ] settings overlay;
            stop_sequences = RP.generation_stop settings overlay;
            output_effort = frozen_effort;
            block_binding_capability =
              resolved.model.capabilities.reasoning_block_binding;
          }
  in
  let body =
    match resolved.route with
    | Openai_responses | Vertex_responses | Bedrock_mantle_responses
    | Alibaba_responses | Meta_responses | Venice_responses
    | Cloudflare_gateway_responses | Google_interactions
    | Vertex_interactions ->
        body
    | Gemini | Vertex_gemini ->
        Provider3_wire.append_hosted Provider3_wire.Gemini_tools body
          hosted_tools
    | Bedrock_converse ->
        Provider3_wire.append_hosted Provider3_wire.Bedrock_tool_config body
          hosted_tools
    | Bedrock_mantle_chat | Bedrock_mantle_messages | Vertex_mistral
    | Vertex_messages | Meta_messages | Venice_chat
    | Cloudflare_workers_chat | Cloudflare_gateway_chat
    | Cloudflare_gateway_messages ->
        Provider3_wire.append_hosted Provider3_wire.Tools_array body
          hosted_tools
  in
  let overlay =
    strip_overlay_keys (strip_hosted_overlay overlay)
      ([
         "accountId"; "gatewayId"; "gatewayApiKey"; "queryParams";
         "project"; "location"; "metadata"; "cacheTtl"; "cacheKey";
         "skipCache"; "collectLog"; "parallelToolCalls"; "serviceTier";
         "promptCacheKey"; "previousInteractionId"; "thinkingLevel";
         "thinkingSummaries"; "safetySettings";
       ]
       @ Provider_zai_venice.venice_native_keys
       @ Provider_google_inter.google_native_keys)
  in
  let body = RP.apply_body_overlay body overlay in
  let body =
    if async_enabled then
      RP.mark_async_responses_body ~tools:config.RP.tools ~settings
        ~history:request.history body
    else body
  in
  match resolved.route with
  | Openai_responses | Vertex_responses | Bedrock_mantle_responses
  | Bedrock_mantle_chat | Bedrock_mantle_messages | Alibaba_responses
  | Meta_responses | Meta_messages | Venice_chat | Venice_responses
  | Cloudflare_workers_chat | Cloudflare_gateway_chat
  | Cloudflare_gateway_responses | Cloudflare_gateway_messages
  | Google_interactions | Vertex_interactions ->
      RP.force_stream_and_model body resolved.wire_model_id
  | Gemini | Vertex_gemini -> remove_fields [ "model"; "stream" ] body
  | Bedrock_converse ->
      body |> remove_fields [ "model"; "stream" ]
      |> set_field "modelId" (Message.String resolved.model.model_id)
  | Vertex_mistral -> RP.force_stream_and_model body resolved.model.model_id
  | Vertex_messages ->
      body |> remove_fields [ "model" ]
      |> set_field "anthropic_version" (Message.String Vertex.anthropic_version)
      |> set_field "stream" (Message.Bool true)

let datetime_now () =
  let tm = Unix.gmtime (Unix.time ()) in
  Printf.sprintf "%04d%02d%02dT%02d%02d%02dZ" (tm.tm_year + 1900)
    (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec

let prepare_extended config (request : Session_runner.request) resolved =
  let request = RP.optimize_system config request resolved.model in
  (* model-request.ts prepare: unsupportedParts, then boundMedia
     with learned caps. *)
  let history =
    Media_lowering.unsupported_history
      ~capabilities_input:resolved.model.capabilities.input
      ~provider:(Some resolved.model.provider_id)
      ~api:
        (Some
           (match resolved.route with
            | Openai_responses | Vertex_responses
            | Bedrock_mantle_responses | Alibaba_responses | Meta_responses
            | Venice_responses | Cloudflare_gateway_responses ->
                "responses"
            | Gemini | Vertex_gemini -> "generate-content"
            | Google_interactions | Vertex_interactions -> "interactions"
            | Bedrock_converse -> "converse"
            | Bedrock_mantle_chat | Vertex_mistral | Venice_chat
            | Cloudflare_workers_chat | Cloudflare_gateway_chat ->
                "chat-completions"
            | Vertex_messages | Bedrock_mantle_messages | Meta_messages
            | Cloudflare_gateway_messages ->
                "messages"))
      request.history
  in
  let history, _sent =
    Media_limit_wire.bound_history ~session_id:request.session_id
      ~route:
        (Media_limit_wire.route ~provider_id:resolved.model.provider_id
           ~model_id:resolved.model.model_id ~base_url:resolved.base_url)
      history
  in
  let request = { request with history } in
  let body = Provider_openai.json_to_string (body_of config request resolved) in
  let user_headers =
    (* Native Cloudflare passthrough auth replaces caller auth
       headers; keyless caller headers stay untouched. *)
    match resolved.auth with
    | Provider_transport.Api_key { header; _ }
      when String.lowercase_ascii header = "cf-aig-authorization" ->
        List.filter
          (fun (name, _) ->
            not
              (List.mem (String.lowercase_ascii name)
                 [ "authorization"; "x-api-key"; "cf-aig-authorization" ]))
          resolved.headers
    | _ -> resolved.headers
  in
  let headers =
    RP.merge_header_options
      [
        (match resolved.route with
         | Vertex_messages | Bedrock_mantle_messages
         | Cloudflare_gateway_messages ->
             Some Provider_anthropic.headers
         | _ -> None);
        Some resolved.route_headers;
        Some user_headers;
        Some (RP.session_headers config request);
      ]
  in
  (* Explicit http.encoding on a SigV4 route: compress first and
     sign the compressed bytes with content-encoding in the signed
     headers, so the payload hash matches what is sent. *)
  let sigv4 =
    match (resolved.route, resolved.bedrock_auth) with
    | ( ( Bedrock_converse | Bedrock_mantle_responses | Bedrock_mantle_chat
        | Bedrock_mantle_messages ),
        Some (Provider_bedrock.Sigv4_auth _) ) ->
        true
    | _ -> false
  in
  let requested_encoding =
    RP.encoding_of config resolved.settings
      ~provider_id:resolved.model.provider_id ~base_url:resolved.base_url
  in
  let body, headers, precompressed =
    if sigv4 then
      match Ai_core.Request_encoding.compress body requested_encoding with
      | Some (encoding, compressed) ->
          ( compressed,
            ( "content-encoding",
              Ai_core.Request_encoding.to_string encoding )
            :: headers,
            true )
      | None -> (body, headers, false)
    else (body, headers, false)
  in
  let headers, auth =
    match (resolved.route, resolved.bedrock_auth, resolved.vertex_auth) with
    | ( ( Bedrock_converse | Bedrock_mantle_responses | Bedrock_mantle_chat
        | Bedrock_mantle_messages ),
        Some (Provider_bedrock.Bearer_auth token),
        _ ) ->
        (headers, Provider_transport.openai_auth token)
    | ( ( Bedrock_converse | Bedrock_mantle_responses | Bedrock_mantle_chat
        | Bedrock_mantle_messages ),
        Some (Provider_bedrock.Sigv4_auth credentials),
        _ ) ->
        ( Provider_bedrock.sign_request
            ~service:
              (if resolved.route = Bedrock_converse then "bedrock"
               else "bedrock-mantle")
            ~url:resolved.url
            ~headers:(("content-type", "application/json") :: headers)
            ~body ~credentials ~datetime:(datetime_now ()) (),
          Provider_transport.No_auth )
    | ( ( Bedrock_converse | Bedrock_mantle_responses | Bedrock_mantle_chat
        | Bedrock_mantle_messages ),
        Some (Provider_bedrock.Default_chain _),
        _ ) ->
        (headers, Provider_transport.No_auth)
    | ( Vertex_gemini | Vertex_messages | Vertex_mistral | Vertex_responses
      | Vertex_interactions ), _, Some plan ->
        ( RP.merge_header_options
            [ Some headers; Some (Vertex.auth_headers plan) ],
          Provider_transport.No_auth )
    | _ -> (headers, resolved.auth)
  in
  let encoding = if precompressed then None else requested_encoding in
  let headers, auth =
    RP.gateway_header_move config resolved.snapshot
      ~package:resolved.package ~settings:resolved.settings ~headers ~auth
  in
  let transport_request =
    Provider_transport.make_request ~url:resolved.url ~body ~headers ~auth
      ~timeouts:resolved.timeouts ?encoding ~curl_path:config.RP.curl_path ()
  in
  (resolved, transport_request)

let prepare_inner config (request : Session_runner.request) =
  let extended =
    match select_model config request with
    | Ok (snapshot, model, _) -> (
        match RP.package_of snapshot model with
        | Some package ->
            route_of_package_model package model.model_id <> None
        | None -> false)
    | Error _ -> false
  in
  if not extended then
    match RP.prepare config request with
    | Ok (resolved, transport_request) -> Ok (Legacy (resolved, transport_request))
    | Error _ as error -> error
  else
    match resolve config request with
    | Error _ as error -> error
    | Ok resolved ->
        (* Credential-chain plans that cannot produce auth fail here
           instead of sending an unauthenticated request. *)
        let resolved =
          match resolved.bedrock_auth with
          | Some (Provider_bedrock.Default_chain { region; profile }) -> (
              match
                Credential_chain.aws_default_chain ~getenv:config.RP.getenv
                  ~region ?profile ()
              with
              | Some credentials ->
                  Ok
                    {
                      resolved with
                      bedrock_auth =
                        Some (Provider_bedrock.Sigv4_auth credentials);
                    }
              | None ->
                  Error
                    (auth_error
                       "AWS default credential chain failed: could not \
                        load credentials from any providers"))
          | _ -> Ok resolved
        in
        match resolved with
        | Error _ as error -> error
        | Ok resolved -> (
            match resolved.vertex_auth with
            | Some Vertex.Application_default_credentials -> (
                match
                  Credential_chain.google_adc_token
                    ~getenv:config.RP.getenv ()
                with
                | Some token ->
                    let resolved =
                      {
                        resolved with
                        vertex_auth = Some (Vertex.OAuth_bearer token);
                      }
                    in
                    let resolved, transport_request =
                      prepare_extended config request resolved
                    in
                    Ok (Extended (resolved, transport_request))
                | None ->
                    Error
                      (auth_error
                         "Google Vertex application default credentials are \
                          not available; configure accessToken or apiKey"))
            | _ ->
                let resolved, transport_request =
                  prepare_extended config request resolved
                in
                Ok (Extended (resolved, transport_request)))

(* ---------- transport wrappers ---------- *)

exception Provider_failure of Provider_openai.error

let stream_sse_parser ?include_done ?terminal
    (transport_request : Provider_transport.request) ~step ~finish ~on_event =
  let emit events = List.iter on_event events in
  let info = ref None in
  let attach (e : Provider_openai.error) =
    match (e.http, !info) with
    | None, Some (info : Provider_transport.response_info) ->
        Provider_openai.with_http e ~url:transport_request.url
          ~status:info.status ~headers:info.headers
    | _ -> e
  in
  try
    match
      Provider_transport.send_sse ?include_done ?terminal
        ~on_info:(fun received -> info := Some received)
        transport_request ~on_payload:(fun payload ->
          match step payload with
          | Ok events -> emit events
          | Error e ->
              raise
                (Provider_failure
                   (if e.Provider_openai.body = None then
                      { e with Provider_openai.body = Some payload }
                    else e)))
    with
    | Error e -> Error (RP.error_of_transport e)
    | Ok _ -> (
        match finish () with
        | Ok events ->
            emit events;
            Ok ()
        | Error e -> Error (error_of_provider (attach e)))
  with Provider_failure e -> Error (error_of_provider (attach e))

let stream_responses ?(metadata_key = "openresponses") ?include_raw
    ?(custom_tools = []) transport_request ~on_event =
  let parser =
    Provider_responses.create_parser ~metadata_key ?include_raw ~custom_tools
      ()
  in
  stream_sse_parser ~terminal:Stream.responses_terminal transport_request
    ~step:(Provider_responses.step parser)
    ~finish:(fun () ->
      if parser.finished then Ok []
      else
        Error
          {
            Provider_openai.message =
              "The stream ended without a finish event.";
            problem = "incomplete-stream";
            status = None;
            code = None; retry_after_ms = None; body = None; http = None; cause = None;
          })
    ~on_event

(* Responses over the session WebSocket (model.transport =
   "websocket": openai/xai plugin defaults, azure responses when
   capable, or settings.transport). Connect failure falls back to
   HTTP sticky for the session (websocket-pool.ts). *)
let websocket_transport resolved =
  match RP.json_string_field "transport" resolved.settings with
  | Some "websocket" -> true
  | Some _ -> false
  | None ->
      List.mem resolved.model.provider_id [ "openai"; "xai" ]
      || (resolved.model.provider_id = "azure"
          && Provider_openai.contains_ci resolved.package "azure/responses"
          && (match RP.json_string_field "apiVersion" resolved.settings with
              | None | Some "v1" -> true
              | Some _ -> false))

(* rotateAfterMs per channel: xai 24m, openai/azure 55m
   (xai-responses.ts / openai-responses.ts / azure.ts). *)
let websocket_rotate_after_ms resolved =
  if resolved.model.provider_id = "xai" then 24 * 60 * 1000
  else 55 * 60 * 1000

let websocket_name resolved =
  match resolved.model.provider_id with
  | "xai" -> "xAI Responses"
  | "azure" -> "Azure OpenAI Responses"
  | _ -> "OpenAI Responses"

(* Explicit settings.transport = "websocket" on any Responses
   route (model.transport); defaults stay openai/xai/azure. *)
let explicit_websocket resolved =
  RP.json_string_field "transport" resolved.settings = Some "websocket"

let stream_responses_ws ~session_id ~name ?rotate_after_ms
    ?(metadata_key = "openresponses") ?include_raw ?(custom_tools = [])
    ?step ?finished transport_request ~on_event =
  let parser =
    Provider_responses.create_parser ~metadata_key ?include_raw ~custom_tools
      ()
  in
  let step =
    Option.value step ~default:(Provider_responses.step parser)
  in
  let finished =
    Option.value finished ~default:(fun () -> parser.finished)
  in
  let failure = ref None in
  let idle_timeout_ms =
    Option.value transport_request.Provider_transport.timeouts.chunk_ms
      ~default:(30 * 60 * 1000)
  in
  match
    Responses_ws.execute ~session:session_id ~name ~idle_timeout_ms
      ?rotate_after_ms transport_request ~on_payload:(fun payload ->
        match step payload with
        | Ok events -> List.iter on_event events
        | Error e -> failure := Some e)
  with
  | Responses_ws.Fallback -> None
  | Responses_ws.Failed error -> Some (Error (RP.error_of_transport error))
  | Responses_ws.Done -> (
      match !failure with
      | Some e -> Some (Error (error_of_provider e))
      | None ->
          if finished () then Some (Ok ())
          else Some (Error (incomplete_stream ())))

(* Gemini continuation (protocols/gemini.ts transport): a chunk may
   carry candidates[0].continuationToken; reaching the output cap
   finishes CONTINUATION and the transport resends the original body
   with the latest token. A dropped connection resumes the same way;
   a timeout does not. *)
let gemini_checkpoint payload =
  match Stream.Json.parse_opt payload with
  | Some json -> (
      match Provider_openai.field "candidates" json with
      | Some (Message.Array (candidate :: _)) ->
          let finish =
            match Provider_openai.string_field "finishReason" candidate with
            | Some "FINISH_REASON_UNSPECIFIED" | None -> None
            | Some reason -> Some reason
          in
          ( Provider_openai.string_field "continuationToken" candidate,
            finish )
      | _ -> (None, None))
  | None -> (None, None)

let stream_gemini_with ~send_sse ?(metadata_key = "google") ?route
    ?include_raw (transport_request : Provider_transport.request) ~on_event =
  let parser =
    Provider_gemini.create_parser ~metadata_key ?route ?include_raw ()
  in
  let token = ref None in
  let finish_reason = ref None in
  let with_token token =
    let body =
      match Json.parse transport_request.Provider_transport.body with
      | Ok (Json.Object fields) ->
          Json.to_string
            (Json.Object
               (("continuationToken", Json.String token)
               :: List.remove_assoc "continuationToken" fields))
      | _ -> transport_request.body
    in
    { transport_request with Provider_transport.body }
  in
  let rec attempt (request : Provider_transport.request) =
    token := None;
    finish_reason := None;
    let failure = ref None in
    let result =
      send_sse request ~on_payload:(fun payload ->
          if !failure = None then begin
            let candidate_token, candidate_finish =
              gemini_checkpoint payload
            in
            (match candidate_token with
             | Some _ -> token := candidate_token
             | None ->
                 if candidate_finish <> None then token := None);
            (match candidate_finish with
             | Some _ -> finish_reason := candidate_finish
             | None -> ());
            match Provider_gemini.step parser payload with
            | Ok events -> List.iter on_event events
            | Error e -> failure := Some e
          end)
    in
    match !failure with
    | Some e ->
        let e =
          match (e.http, result) with
          | None, Ok (info : Provider_transport.response_info) ->
              Provider_openai.with_http e ~url:request.url
                ~status:info.status ~headers:info.headers
          | _ -> e
        in
        Error (error_of_provider e)
    | None -> (
        let resumable =
          !token <> None
          && (!finish_reason = None || !finish_reason = Some "CONTINUATION")
        in
        match result with
        | Error error ->
            if resumable && error.Provider_transport.problem = "network" then
              begin
                let resume_token = Option.get !token in
                ignore (Provider_gemini.next_request parser);
                attempt (with_token resume_token)
              end
            else Error (RP.error_of_transport error)
        | Ok _ ->
            if resumable then begin
              let resume_token = Option.get !token in
              ignore (Provider_gemini.next_request parser);
              attempt (with_token resume_token)
            end
            else if !finish_reason = Some "CONTINUATION" then
              Error
                (error_of_provider
                   {
                     Provider_openai.message =
                       "Gemini continued the response without a token";
                     problem = "invalid-output";
                     status = None;
                     code = None; retry_after_ms = None; body = None; http = None; cause = None;
                   })
            else
              let events = Provider_gemini.finish_events parser in
              if events = [] && not parser.finished then
                Error (incomplete_stream ())
              else begin
                List.iter on_event events;
                Ok ()
              end)
  in
  attempt transport_request

let stream_gemini ?metadata_key ?route ?include_raw transport_request
    ~on_event =
  stream_gemini_with
    ~send_sse:(fun request ~on_payload ->
      (* gemini defines no terminal predicate; continuation hops
         are driven by finishReason, not by frame truncation. *)
      Provider_transport.send_sse ~terminal:Stream.never_terminal request
        ~on_payload)
    ?metadata_key ?route ?include_raw transport_request ~on_event

let stream_bedrock ?include_raw transport_request ~on_event =
  let parser = Provider_bedrock.create_parser ?include_raw () in
  let decoder = Provider_bedrock.create_frame_decoder () in
  let failure = ref None in
  let feed chunk =
    match Provider_bedrock.feed_frames decoder chunk with
    | Error e -> failure := Some e
    | Ok frames ->
        List.iter
          (fun frame ->
            if !failure = None then
              match Provider_bedrock.frame_to_json frame with
              | Error e -> failure := Some e
              | Ok None -> ()
              | Ok (Some json) -> (
                  match Provider_bedrock.step parser json with
                  | Ok events -> List.iter on_event events
                  | Error e -> failure := Some e))
          frames
  in
  match Provider_transport.send_stream transport_request ~on_chunk:feed with
  | Error e -> Error (RP.error_of_transport e)
  | Ok _ -> (
      match !failure with
      | Some e -> Error (error_of_provider e)
      | None -> (
          match Provider_bedrock.finish_frames decoder with
          | Error e -> Error (error_of_provider e)
          | Ok _ ->
              let events = Provider_bedrock.finish_events parser in
              if events = [] then Error (incomplete_stream ())
              else begin
                List.iter on_event events;
                Ok ()
              end))

let stream_vertex_messages ?include_raw transport_request ~on_event =
  let parser =
    Provider_anthropic.create_parser ~metadata_key:Vertex.metadata_key
      ?include_raw ()
  in
  try
    match
      (if Option.value include_raw ~default:false then
         Provider_transport.send_sse ~terminal:Stream.never_terminal
           transport_request
       else
         Provider_transport.send_sse ~events:Provider_anthropic.sse_events
           ~terminal:Stream.never_terminal transport_request)
        ~on_payload:(fun payload ->
          match Provider_anthropic.step parser payload with
          | Ok events -> List.iter on_event events
          | Error e -> raise (Provider_failure e))
    with
    | Error e -> Error (RP.error_of_transport e)
    | Ok _ -> Ok ()
  with Provider_failure e -> Error (error_of_provider e)

let google_error_of (e : Provider_google_inter.error) : Provider_openai.error =
  {
    message = e.message;
    problem = e.problem;
    status = e.status;
    code = e.code;
    retry_after_ms = e.retry_after_ms;
    body = e.body;
    http = e.http;
    cause = e.cause;
  }

(* Google Interactions continuation transport: checkpoint token
   tracking, content-since-token and pending-tool guards, reconnect
   budget without progress, stored-owner continuation; HTTP errors
   never resume (google-interactions.ts transport). *)
let stream_google ?(metadata_key = "google") ?route ?(include_raw = false)
    ?(provider_id = "google")
    (transport_request : Provider_transport.request) ~on_event =
  let parser =
    Provider_google_inter.create_google_parser ~metadata_key ?route
      ~include_raw ()
  in
  let initial_body =
    match Json.parse transport_request.body with
    | Ok json -> RP.message_json_of_json json
    | Error _ -> Message.Object []
  in
  let stored =
    Provider_openai.field "store" initial_body = Some (Message.Bool true)
  in
  let rec run body resume_token reconnects last_error =
    let request =
      {
        transport_request with
        Provider_transport.body = Provider_openai.json_to_string body;
      }
    in
    let token = ref resume_token in
    let owner = ref None in
    let status = ref None in
    let content_since_token = ref false in
    let terminal = ref false in
    let pending_tools = ref [] in
    let step_error = ref None in
    let info = ref None in
    let result =
      Provider_transport.send_sse
        ~terminal:Stream.google_interactions_terminal
        ~on_info:(fun received -> info := Some received)
        request ~on_payload:(fun payload ->
          if !step_error = None && not !terminal then
            match Stream.Json.parse_opt payload with
            | None ->
                step_error :=
                  Some
                    (Provider_google_inter.event_error
                       Provider_google_inter.google_adapter
                       (Printf.sprintf "Invalid %s stream event" parser.route)
                       payload)
            | Some json -> (
                (match Provider_openai.string_field "event_type" json with
                 | Some "interaction.created" ->
                     owner :=
                       (match Provider_openai.field "interaction" json with
                        | Some interaction ->
                            Provider_openai.string_field "id" interaction
                        | None -> None)
                 | Some "interaction.status_update" ->
                     status := Provider_openai.string_field "status" json;
                     (match
                        Provider_openai.string_field "interaction_id" json
                      with
                      | Some _ as id -> owner := id
                      | None -> ());
                     (match
                        Provider_openai.string_field "continuation_token" json
                      with
                      | Some next when Some next <> !token ->
                          token := Some next;
                          content_since_token := false
                      | _ -> ())
                 | Some "interaction.completed" ->
                     terminal := true;
                     let interaction =
                       Option.value
                         (Provider_openai.field "interaction" json)
                         ~default:(Message.Object [])
                     in
                     status :=
                       Provider_openai.string_field "status" interaction;
                     (match Provider_openai.string_field "id" interaction with
                      | Some _ as id -> owner := id
                      | None -> ());
                     (match
                        Provider_openai.string_field "continuation_token"
                          interaction
                      with
                      | Some next ->
                          token := Some next;
                          content_since_token := false
                      | None -> ())
                 | Some "step.start" ->
                     let index =
                       Option.value
                         (Provider_openai.int_field "index" json)
                         ~default:0
                     in
                     let step =
                       Option.value (Provider_openai.field "step" json)
                         ~default:(Message.Object [])
                     in
                     if
                       Provider_openai.string_field "type" step
                       = Some "function_call"
                     then pending_tools := index :: !pending_tools;
                     if
                       List.mem index !pending_tools
                       || (match Provider_openai.field "content" step with
                           | Some (Message.Array (_ :: _)) -> true
                           | _ -> false)
                       || (match Provider_openai.field "summary" step with
                           | Some (Message.Array (_ :: _)) -> true
                           | _ -> false)
                       || Provider_openai.string_field "signature" step <> None
                     then content_since_token := true
                 | Some "step.delta" -> content_since_token := true
                 | Some "step.stop" ->
                     let index =
                       Option.value
                         (Provider_openai.int_field "index" json)
                         ~default:0
                     in
                     if List.mem index !pending_tools then begin
                       pending_tools :=
                         List.filter (fun i -> i <> index) !pending_tools;
                       content_since_token := true
                     end
                 | _ -> ());
                match Provider_google_inter.google_step parser payload with
                | Ok events -> List.iter on_event events
                | Error e -> step_error := Some e))
    in
    match !step_error with
    | Some e ->
        let e = google_error_of e in
        let e =
          match (e.http, !info) with
          | None, Some (info : Provider_transport.response_info) ->
              Provider_openai.with_http e ~url:request.url
                ~status:info.status ~headers:info.headers
          | _ -> e
        in
        Error (error_of_provider e)
    | None ->
        let needs_continuation =
          !status = Some Provider_google_inter.continuation_status
        in
        let resumable =
          needs_continuation
          || (not !terminal
              && (!status = None || !status = Some "in_progress"))
        in
        let new_token = !token <> None && !token <> resume_token in
        let dropped =
          match result with
          | Error error when error.Provider_transport.problem = "network" ->
              Some error
          | _ -> None
        in
        if
          !token <> None && resumable && not !content_since_token
          && (!terminal || !pending_tools = [])
          && ((not needs_continuation) || new_token)
          && (match result with
              | Ok _ -> true
              | Error _ -> dropped <> None)
        then
          let reconnects = if new_token then 0 else reconnects + 1 in
          let last_error =
            match dropped with
            | Some _ as dropped -> dropped
            | None -> if new_token then None else last_error
          in
          if
            reconnects
            > Provider_google_inter.max_stream_reconnects_without_progress
          then
            match last_error with
            | None -> Error (incomplete_stream ())
            | Some error ->
                Error (RP.error_of_transport_for provider_id error)
          else begin
            List.iter on_event
              (Provider_google_inter.google_next_request parser);
            let token_value = Option.get !token in
            let next_body =
              match initial_body with
              | Message.Object fields ->
                  let fields =
                    List.filter
                      (fun (k, _) ->
                        k <> "continuation_token"
                        && not
                             (stored && !owner <> None
                              && (k = "input"
                                  || k = "previous_interaction_id")))
                      fields
                  in
                  let fields =
                    fields
                    @ [ ("continuation_token", Message.String token_value) ]
                  in
                  let fields =
                    if stored then
                      match !owner with
                      | Some owner ->
                          fields
                          @ [ ("previous_interaction_id", Message.String owner) ]
                      | None -> fields
                    else fields
                  in
                  Message.Object fields
              | other -> other
            in
            run next_body !token reconnects last_error
          end
        else
          match result with
          | Error error ->
              Error (RP.error_of_transport_for provider_id error)
          | Ok _ ->
              if parser.finished then Ok ()
              else Error (incomplete_stream ())
  in
  run initial_body None 0 None

let stream_venice_chat ?(include_raw = false) transport_request ~on_event =
  let parser =
    Provider_zai_venice.create_venice_parser ~include_raw ()
  in
  stream_sse_parser ~include_done:true ~terminal:Stream.done_terminal
    transport_request
    ~step:(Provider_zai_venice.venice_step parser)
    ~finish:(fun () -> Provider_zai_venice.venice_finish_events parser)
    ~on_event

(* Cloudflare Chat: capture reasoning_details and the observed
   scalar reasoning field for native replay. *)
let stream_cloudflare_chat ~metadata_key ?(include_raw = false) ?custom_tools
    transport_request ~on_event =
  let parser =
    Provider_openai.create_parser ~metadata_key ~include_raw ?custom_tools ()
  in
  let details = ref [] in
  let scalar_field = ref None in
  let scalar_text = Buffer.create 64 in
  let decorate events =
    List.map
      (function
        | Turn.Reasoning_end r ->
            let fields = [] in
            let fields =
              if !details = [] then fields
              else
                fields
                @ [
                    ( "reasoningDetails",
                      Message.Array (List.rev !details) );
                  ]
            in
            let fields =
              match !scalar_field with
              | Some field ->
                  fields
                  @ [
                      ("reasoningField", Message.String field);
                      ( "reasoningOpaque",
                        Message.String (Buffer.contents scalar_text) );
                    ]
              | None -> fields
            in
            if fields = [] then Turn.Reasoning_end r
            else
              Turn.Reasoning_end
                {
                  r with
                  native =
                    Some
                      ((metadata_key, Message.Object fields)
                       :: List.filter
                            (fun (k, _) -> k <> metadata_key)
                            (Option.value r.native ~default:[]));
                }
        | event -> event)
      events
  in
  let capture payload =
    match Stream.Json.parse_opt payload with
    | Some json -> (
        match Provider_openai.field "choices" json with
        | Some (Message.Array (choice :: _)) -> (
            match Provider_openai.field "delta" choice with
            | Some delta ->
                (match Provider_openai.field "reasoning_details" delta with
                 | Some (Message.Array items) ->
                     details := List.rev_append items !details
                 | _ -> ());
                List.iter
                  (fun field ->
                    match Provider_openai.string_field field delta with
                    | Some text when text <> "" ->
                        scalar_field := Some field;
                        Buffer.add_string scalar_text text
                    | _ -> ())
                  [ "reasoning_content"; "reasoning"; "reasoning_text" ]
            | None -> ())
        | _ -> ())
    | None -> ()
  in
  stream_sse_parser ~include_done:true ~terminal:Stream.done_terminal
    transport_request
    ~step:(fun payload ->
      capture payload;
      match Provider_openai.step parser payload with
      | Ok events -> Ok (decorate events)
      | Error _ as error -> error)
    ~finish:(fun () ->
      match Provider_openai.finish_events parser with
      | Ok events -> Ok (decorate events)
      | Error _ as error -> error)
    ~on_event

(* Adapter media lowering raises Failure with the original
   invalidRequest wording. *)
let prepare config request =
  try prepare_inner config request
  with Failure message ->
    Error
      (RP.make_provider_error ~type_:"provider.invalid-request" ~message ())

let stream ?on_event ?(include_raw = false) config request =
  (* runner/{llm,step}.ts recoverMedia, as in Runner_provider. *)
  let rec attempt recoveries =
    match prepare config request with
    | Error _ as error -> error
    | Ok (Legacy (resolved, transport_request)) ->
        RP.stream ?on_event ~include_raw ~prepared:(resolved, transport_request) config request
    | Ok (Extended (resolved, transport_request)) ->
      let events = ref [] in
      let emit event =
        events := event :: !events;
        config.RP.on_event event;
        Option.iter (fun callback -> callback event) on_event
      in
      let custom_tools =
        Provider_responses.custom_tools config.RP.tools
          (Option.value resolved.model.capabilities.tools_freeform ~default:[])
      in
      let result =
        match resolved.route with
        | Openai_responses -> (
            match
              if websocket_transport resolved then
                stream_responses_ws ~session_id:request.session_id
                  ~name:(websocket_name resolved)
                  ~rotate_after_ms:(websocket_rotate_after_ms resolved)
                  ~include_raw ~custom_tools transport_request
                  ~on_event:emit
              else None
            with
            | Some result -> result
            | None ->
                stream_responses ~include_raw ~custom_tools transport_request
                  ~on_event:emit)
        | Vertex_responses -> (
            match
              if explicit_websocket resolved then
                stream_responses_ws ~session_id:request.session_id
                  ~name:"OpenAI Responses"
                  ~rotate_after_ms:(websocket_rotate_after_ms resolved)
                  ~metadata_key:Vertex.metadata_key ~include_raw
                  ~custom_tools transport_request ~on_event:emit
              else None
            with
            | Some result -> result
            | None ->
                stream_responses ~metadata_key:Vertex.metadata_key
                  ~include_raw ~custom_tools transport_request
                  ~on_event:emit)
        | Gemini ->
            stream_gemini ~include_raw transport_request ~on_event:emit
        | Vertex_gemini ->
            stream_gemini ~metadata_key:Vertex.metadata_key ~include_raw
              ~route:"google-vertex/gemini" transport_request ~on_event:emit
        | Bedrock_converse ->
            stream_bedrock ~include_raw transport_request ~on_event:emit
        | Vertex_messages ->
            stream_vertex_messages ~include_raw transport_request
              ~on_event:emit
        | Vertex_mistral ->
            let parser = Provider_mistral.create_parser ~include_raw () in
            (* mistral-chat: sseWithDone framing, [DONE] terminal. *)
            stream_sse_parser ~include_done:true
              ~terminal:Stream.done_terminal transport_request
              ~step:(Provider_mistral.step parser)
              ~finish:(fun () -> Provider_mistral.finish_events parser)
              ~on_event:emit
        | Bedrock_mantle_responses -> (
            match
              if explicit_websocket resolved then
                stream_responses_ws ~session_id:request.session_id
                  ~name:"OpenAI Responses"
                  ~rotate_after_ms:(websocket_rotate_after_ms resolved)
                  ~metadata_key:Provider_bedrock.mantle_metadata_key
                  ~include_raw ~custom_tools transport_request
                  ~on_event:emit
              else None
            with
            | Some result -> result
            | None ->
                stream_responses
                  ~metadata_key:Provider_bedrock.mantle_metadata_key
                  ~include_raw ~custom_tools transport_request
                  ~on_event:emit)
        | Bedrock_mantle_chat -> (
            match
              Provider_transport.stream_openai
                ~metadata_key:Provider_bedrock.mantle_metadata_key
                ~include_raw ~custom_tools transport_request ~on_event:emit
            with
            | Ok _ -> Ok ()
            | Error error -> Error (RP.error_of_transport error))
        | Bedrock_mantle_messages -> (
            match
              Provider_transport.stream_anthropic
                ~metadata_key:Provider_bedrock.mantle_metadata_key
                ~include_raw transport_request ~on_event:emit
            with
            | Ok _ -> Ok ()
            | Error error -> Error (RP.error_of_transport error))
        | Meta_responses ->
            let parser =
              Provider_meta.create_parser ~include_raw ~custom_tools ()
            in
            (match
               if explicit_websocket resolved then
                 stream_responses_ws ~session_id:request.session_id
                   ~name:"Meta Responses"
                   ~rotate_after_ms:(websocket_rotate_after_ms resolved)
                   ~include_raw ~custom_tools
                   ~step:(Provider_meta.step parser)
                   ~finished:(fun () -> parser.Provider_meta.inner.finished)
                   transport_request ~on_event:emit
               else None
             with
             | Some result -> result
             | None ->
            stream_sse_parser ~terminal:Stream.responses_terminal
              transport_request ~step:(Provider_meta.step parser)
              ~finish:(fun () ->
                if parser.Provider_meta.inner.finished then Ok []
                else
                  Error
                    {
                      Provider_openai.message =
                        "The stream ended without a finish event.";
                      problem = "incomplete-stream";
                      status = None;
                      code = None;
                      retry_after_ms = None;
                      body = None;
                      http = None; cause = None;
                    })
              ~on_event:emit)
        | Meta_messages ->
            let parser =
              Provider_meta.create_messages_parser ~include_raw ()
            in
            stream_sse_parser ~terminal:Stream.never_terminal
              transport_request ~step:(Provider_meta.messages_step parser)
              ~finish:(fun () ->
                if Provider_meta.messages_finished parser then Ok []
                else
                  Error
                    {
                      Provider_openai.message =
                        "The stream ended without a finish event.";
                      problem = "incomplete-stream";
                      status = None;
                      code = None;
                      retry_after_ms = None;
                      body = None;
                      http = None; cause = None;
                    })
              ~on_event:emit
        | Google_interactions ->
            stream_google ~include_raw
              ~provider_id:resolved.model.provider_id transport_request
              ~on_event:emit
        | Vertex_interactions ->
            stream_google ~metadata_key:"vertex"
              ~route:"google-vertex/interactions" ~include_raw
              transport_request ~on_event:emit
        | Venice_chat ->
            stream_venice_chat ~include_raw transport_request
              ~on_event:emit
        | Venice_responses -> (
            match
              if explicit_websocket resolved then
                stream_responses_ws ~session_id:request.session_id
                  ~name:"OpenAI Responses"
                  ~rotate_after_ms:(websocket_rotate_after_ms resolved)
                  ~metadata_key:"venice" ~include_raw ~custom_tools
                  transport_request ~on_event:emit
              else None
            with
            | Some result -> result
            | None ->
                stream_responses ~metadata_key:"venice" ~include_raw
                  ~custom_tools transport_request ~on_event:emit)
        | Cloudflare_workers_chat | Cloudflare_gateway_chat ->
            stream_cloudflare_chat
              ~metadata_key:resolved.model.provider_id ~include_raw
              ~custom_tools transport_request ~on_event:emit
        | Cloudflare_gateway_responses -> (
            match
              if explicit_websocket resolved then
                stream_responses_ws ~session_id:request.session_id
                  ~name:"OpenAI Responses"
                  ~rotate_after_ms:(websocket_rotate_after_ms resolved)
                  ~metadata_key:"cloudflare-ai-gateway" ~include_raw
                  ~custom_tools transport_request ~on_event:emit
              else None
            with
            | Some result -> result
            | None ->
                stream_responses ~metadata_key:"cloudflare-ai-gateway"
                  ~include_raw ~custom_tools transport_request
                  ~on_event:emit)
        | Cloudflare_gateway_messages -> (
            match
              Provider_transport.stream_anthropic
                ~metadata_key:"cloudflare-ai-gateway" ~include_raw
                transport_request ~on_event:emit
            with
            | Ok _ -> Ok ()
            | Error error -> Error (RP.error_of_transport error))
        | Alibaba_responses ->
            let parser =
              Provider_alibaba.create_responses_parser ~include_raw ~custom_tools ()
            in
            (match
               if explicit_websocket resolved then
                 stream_responses_ws ~session_id:request.session_id
                   ~name:"Alibaba Responses"
                   ~rotate_after_ms:(websocket_rotate_after_ms resolved)
                   ~include_raw ~custom_tools
                   ~step:(Provider_alibaba.responses_step parser)
                   ~finished:(fun () ->
                     parser.Provider_alibaba.inner.finished)
                   transport_request ~on_event:emit
               else None
             with
             | Some result -> result
             | None ->
            stream_sse_parser ~terminal:Stream.responses_terminal
              transport_request ~step:(Provider_alibaba.responses_step parser)
              ~finish:(fun () ->
                if parser.Provider_alibaba.inner.finished then Ok []
                else
                  Error
                    {
                      Provider_openai.message =
                        "The stream ended without a finish event.";
                      problem = "incomplete-stream";
                      status = None;
                      code = None; retry_after_ms = None; body = None; http = None; cause = None;
                    })
              ~on_event:emit)
      in
      (match result with
       | Ok () -> Ok (List.rev !events)
       | Error error ->
           let route =
             Media_limit_wire.route
               ~provider_id:resolved.model.provider_id
               ~model_id:resolved.model.model_id
               ~base_url:resolved.base_url
           in
           let _history, sent =
             Media_limit_wire.bound_history
               ~session_id:request.session_id ~route request.history
           in
           if
             recoveries > 0 && !events = []
             && Media_limit_wire.record_failure
                  ~session_id:request.session_id ~route
                  ~problem:error.error.type_ ~message:error.error.message
                  ~sent
           then attempt (recoveries - 1)
           else Error error)
  in
  attempt Media_limit_wire.max_media_recoveries

let provider config request = stream config request

let make_provider = provider

(* Native provider compaction (compaction.ts compactNatively):
   trigger when the route supports it (retained user messages
   precede the checkpoint), else the endpoint replacement
   window, else the original unsupported wording. The request
   is the unchanged window through the same Responses lowering
   as a turn; the body overlay rides along as prepared.options. *)
let compact_native config (request : Session_runner.request) ~retained =
  let legacy_unsupported =
    match select_model config request with
    | Ok (snapshot, model, _variant) -> (
        match RP.package_of snapshot model with
        | Some package
          when route_of_package_model package model.model_id = None -> (
            match RP.route_of_package package with
            | Some route ->
                Some
                  (RP.make_provider_error
                     ~type_:"provider.unsupported-operation"
                     ~message:
                       (Printf.sprintf
                          "Native compaction is not supported for %s/%s"
                          model.provider_id (RP.route_api_name route))
                     ())
            | None -> None)
        | _ -> None)
    | Error _ -> None
  in
  match legacy_unsupported with
  | Some error -> Error error
  | None -> (
  match resolve config request with
  | Error _ as error -> error
  | Ok resolved -> (
      let package = RP.normalize_package resolved.package in
      let api =
        if resolved.route <> Openai_responses then None
        else if Provider_openai.contains_ci package "azure" then
          Some Provider_compact.Azure_responses
        else if Provider_openai.contains_ci package "xai" then
          Some Provider_compact.Xai_responses
        else Some Provider_compact.Openai_responses
      in
      match api with
      | None ->
          Error
            (RP.make_provider_error
               ~type_:"provider.unsupported-operation"
               ~message:
                 (Printf.sprintf
                    "Native compaction is not supported for %s/%s"
                    resolved.model.provider_id
                    (route_to_string resolved.route))
               ())
      | Some api ->
          let paths = config.RP.attachment_paths request.history in
          let hosted_items = RP.hosted_items request in
          let hosted_ids =
            List.filter_map
              (function
                | Message.Object fields -> (
                    match List.assoc_opt "id" fields with
                    | Some (Message.String id) -> Some id
                    | _ -> None)
                | _ -> None)
              hosted_items
          in
          let responses_request =
            {
              (Provider_responses.default_request
                 ~provider:resolved.model.provider_id
                 ~model:resolved.model.model_id
                 (RP.openai_messages ?paths
                    ~exclude_result_ids:hosted_ids request))
              with
              Provider_responses.tools =
                (if resolved.model.capabilities.tools then config.RP.tools
                 else []);
              prompt_cache_key =
                RP.responses_prompt_cache_key config request
                  ~provider_id:resolved.model.provider_id
                  ~package:resolved.package ~settings:resolved.settings;
              hosted_tools =
                hosted_declarations resolved.settings resolved.body_overlay;
              hosted_items;
              freeform_formats =
                Option.value resolved.model.capabilities.tools_freeform
                ~default:[];
              options =
                {
                  Provider_responses.default_options with
                  store = Some false;
                  include_ = Some [ "reasoning.encrypted_content" ];
                  reasoning_effort =
                    effort_of resolved resolved.settings
                      resolved.body_overlay;
                };
            }
          in
          let headers, auth =
            RP.gateway_header_move config resolved.snapshot
              ~package:resolved.package ~settings:resolved.settings
              ~headers:resolved.headers ~auth:resolved.auth
          in
          let compact_config =
            {
              (Provider_compact.default_config
                 ~base_url:resolved.base_url)
              with
              headers;
              auth;
              timeouts = resolved.timeouts;
              curl_path = config.RP.curl_path;
              encoding =
                RP.encoding_of config resolved.settings
                  ~provider_id:resolved.model.provider_id
                  ~base_url:resolved.base_url;
            }
          in
          let overlay =
            Option.map RP.message_json_of_json resolved.body_overlay
          in
          let mechanism =
            if Provider_compact.can_compact ~mechanism:"trigger" api then
              Some "trigger"
            else None
          in
          match
            Provider_compact.compact compact_config api ?mechanism
              ?overlay responses_request
          with
          | Error error -> Error (error_of_provider error)
          | Ok (`Trigger response) ->
              Ok
                ( retained
                  @ [ Provider_compact.checkpoint_json response.checkpoint ],
                  response.usage )
          | Ok (`Endpoint response) ->
              Ok
                ( Provider_compact.replacement_window_json
                    response.replacement,
                  response.usage )) )
