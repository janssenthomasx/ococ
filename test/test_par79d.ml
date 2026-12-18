open Ocaml_opencode_lib

(* par79d: Kong/Bifrost/Portkey gateway key-header move
   (plugin/provider/{kong,bifrost,portkey}.ts http.request hooks)
   and prompt_cache_key session affinity per route
   (protocols/shared.ts acceptsAffinity/sendsPromptCacheKey,
   openai-chat.ts vs open-responses.ts/mistral-chat.ts/
   venice-chat.ts defaults, prompt-cache-key.ts catalog list).
   Prepare-only, no network. *)

module RP = Runner_provider
module RR = Runner_routing

let check name condition =
  if not condition then failwith ("par79d: " ^ name)

let contains haystack needle = Provider_openai.contains_ci haystack needle

let json_object fields = Json.Object fields
let json_string value = Json.String value
let json_bool value = Json.Bool value

let make_model ~provider_id ~id ?package ?settings () =
  {
    Models_catalog.id;
    model_id = id;
    provider_id;
    canonical = None;
    type_ = "chat";
    family = None;
    name = id;
    package;
    settings;
    headers = None;
    body = None;
    capabilities =
      {
        Models_catalog.tools = true;
        input = [ "text" ];
        output = [ "text" ];
        temperature = None;
        reasoning_updates = None;
        reasoning_block_binding = None;
        tools_async = None;
        tools_freeform = None;
        tools_updates = [];
        system_updates = None;
      };
    variants = [];
    released = 1.;
    cost = [];
    status = "active";
    enabled = true;
    limit_context = 200_000;
    limit_input = None;
    speed = None;
    promotion = None;
    limit_output = 4096;
  }

let make_snapshot ~id ~package ?(activation = Models_catalog.Auto) ?settings
    ?headers ?(environment = []) models =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider id) with
        activation;
        package;
        settings;
        headers;
      };
    models;
    environment;
  }

let request ?(session_id = "ses_par79d") provider_id model_id :
    Session_runner.request =
  {
    session_id;
    agent = Agent.default_info "build";
    model = { Message.id = model_id; providerID = provider_id; variant = None };
    step = 1;
    attempt = 1;
    last_step = false;
    system = [ "system prompt" ];
    history = [ Message.user "hello" ];
  }

let base_settings ?(extra = []) () =
  json_object
    ([
       ("baseURL", json_string "https://gateway.example/v1");
       ("apiKey", json_string "settings-key");
     ]
    @ extra)

let gateway_snapshot id ?activation ?settings ?headers () =
  make_snapshot ~id ~package:"@opencode/ai/providers/openai-compatible"
    ?activation
    ~settings:(Option.value settings ~default:(base_settings ()))
    ?headers
    [ make_model ~provider_id:id ~id:"m" () ]

let prepare_ok config req =
  match RR.prepare config req with
  | Ok (RR.Legacy (_, transport)) -> transport
  | Ok (RR.Extended (_, transport)) -> transport
  | Error error -> failwith error.error.message

let final_headers transport =
  match Provider_transport.auth_headers transport with
  | Ok headers -> headers
  | Error error -> failwith error.message

let header name transport =
  Provider_transport.header_value name (final_headers transport)

let has_cache_key (transport : Provider_transport.request) =
  contains transport.body "\"prompt_cache_key\""

let () =
  let no_credentials = Credential.create_store () in
  let config_of catalog ?credentials ?(getenv = fun _ -> None)
      ?parent_session_id () =
    RP.create ~catalog
      ~credentials:(Option.value credentials ~default:no_credentials)
      ~getenv ?parent_session_id ()
  in
  (* --- Kong: known key moves Authorization -> apikey --- *)
  let kong = gateway_snapshot "kong" () in
  let transport =
    prepare_ok (config_of [ kong ] ()) (request "kong" "m")
  in
  check "kong settings key in apikey" (header "apikey" transport = Some "settings-key");
  check "kong authorization removed" (header "authorization" transport = None);
  let credentials = Credential.create_store () in
  ignore
    (Credential.create credentials ~id:"cred_kong" ~integration_id:"kong"
       (Credential.Key { key = "stored-kong"; metadata = None }));
  let transport =
    prepare_ok (config_of [ kong ] ~credentials ()) (request "kong" "m")
  in
  check "kong stored key in apikey" (header "apikey" transport = Some "stored-kong");
  check "kong stored authorization removed"
    (header "authorization" transport = None);
  let transport =
    prepare_ok
      (config_of [ kong ]
         ~getenv:(function "KONG_API_KEY" -> Some "env-kong" | _ -> None)
         ())
      (request "kong" "m")
  in
  check "kong env key in apikey" (header "apikey" transport = Some "env-kong");
  (* A header token OpenCode does not know stays a bearer token. *)
  let kong_header =
    gateway_snapshot "kong" ~activation:Models_catalog.Enabled
      ~settings:(json_object [ ("baseURL", json_string "https://kong.example/v1") ])
      ~headers:[ ("authorization", "Bearer header-token") ]
      ()
  in
  let transport =
    prepare_ok (config_of [ kong_header ] ()) (request "kong" "m")
  in
  check "kong header token stays bearer"
    (header "authorization" transport = Some "Bearer header-token");
  check "kong header token not moved" (header "apikey" transport = None);
  (* A saved key sent from headers still moves, even keyless. *)
  let kong_keyless =
    gateway_snapshot "kong"
      ~settings:
        (json_object
           [
             ("baseURL", json_string "https://kong.example/v1");
             ("apiKey", json_bool false);
           ])
      ~headers:[ ("authorization", "Bearer stored-kong") ]
      ()
  in
  let transport =
    prepare_ok (config_of [ kong_keyless ] ~credentials ()) (request "kong" "m")
  in
  check "kong saved header key moves"
    (header "apikey" transport = Some "stored-kong"
    && header "authorization" transport = None);
  (* A hand-written package's key stays where the package put it. *)
  let kong_anthropic =
    make_snapshot ~id:"kong" ~package:"@opencode/ai/providers/anthropic"
      ~settings:(base_settings ())
      [ make_model ~provider_id:"kong" ~id:"m" () ]
  in
  let transport =
    prepare_ok (config_of [ kong_anthropic ] ()) (request "kong" "m")
  in
  check "kong anthropic package not moved"
    (header "apikey" transport = None
    && header "x-api-key" transport = Some "settings-key");
  (* --- Bifrost: known virtual key moves to x-bf-vk --- *)
  let bifrost = gateway_snapshot "bifrost" () in
  let transport =
    prepare_ok (config_of [ bifrost ] ()) (request "bifrost" "m")
  in
  check "bifrost settings key in x-bf-vk"
    (header "x-bf-vk" transport = Some "settings-key");
  check "bifrost authorization removed"
    (header "authorization" transport = None);
  let bifrost_header =
    gateway_snapshot "bifrost" ~activation:Models_catalog.Enabled
      ~settings:
        (json_object [ ("baseURL", json_string "https://bf.example/v1") ])
      ~headers:[ ("authorization", "Bearer identity-token") ]
      ()
  in
  let transport =
    prepare_ok (config_of [ bifrost_header ] ()) (request "bifrost" "m")
  in
  check "bifrost identity token stays bearer"
    (header "authorization" transport = Some "Bearer identity-token"
    && header "x-bf-vk" transport = None);
  (* --- Portkey: bearer copied to x-portkey-api-key, kept too --- *)
  let portkey = gateway_snapshot "portkey" () in
  let transport =
    prepare_ok (config_of [ portkey ] ()) (request "portkey" "m")
  in
  check "portkey key copied"
    (header "x-portkey-api-key" transport = Some "settings-key");
  check "portkey authorization kept"
    (header "authorization" transport = Some "Bearer settings-key");
  let portkey_preset =
    gateway_snapshot "portkey"
      ~headers:[ ("x-portkey-api-key", "preset-key") ]
      ()
  in
  let transport =
    prepare_ok (config_of [ portkey_preset ] ()) (request "portkey" "m")
  in
  check "portkey preset key stays"
    (header "x-portkey-api-key" transport = Some "preset-key"
    && header "authorization" transport = Some "Bearer settings-key");
  let portkey_header =
    gateway_snapshot "portkey" ~activation:Models_catalog.Enabled
      ~settings:
        (json_object [ ("baseURL", json_string "https://pk.example/v1") ])
      ~headers:[ ("authorization", "Bearer jwt-token") ]
      ()
  in
  let transport =
    prepare_ok (config_of [ portkey_header ] ()) (request "portkey" "m")
  in
  check "portkey header jwt copied"
    (header "x-portkey-api-key" transport = Some "jwt-token");
  (* --- prompt_cache_key: chat affinity packages --- *)
  let chat_snapshot provider_id package ?settings () =
    make_snapshot ~id:provider_id ~package
      ~settings:(Option.value settings ~default:(base_settings ()))
      [ make_model ~provider_id ~id:"m" () ]
  in
  List.iter
    (fun (provider_id, package) ->
      let transport =
        prepare_ok
          (config_of [ chat_snapshot provider_id package () ] ())
          (request provider_id "m")
      in
      check
        ("chat affinity package " ^ package)
        (contains transport.body "\"prompt_cache_key\":\"ses_par79d\""))
    [
      ("openai", "@opencode/ai/providers/openai/chat");
      ("azure", "@opencode/ai/providers/azure/chat");
      ("cerebras", "@opencode/ai/providers/cerebras");
      ("deepinfra", "@opencode/ai/providers/deepinfra");
      ("digitalocean", "@opencode/ai/providers/digitalocean/chat");
      ("fireworks", "@opencode/ai/providers/fireworks");
      ("meta", "@opencode/ai/providers/meta/chat");
      ("moonshotai", "@opencode/ai/providers/moonshot/chat");
      ("openrouter", "@opencode/ai/providers/openrouter");
    ];
  (* prompt-cache-key plugin catalog providers, openai-compatible. *)
  List.iter
    (fun provider_id ->
      let transport =
        prepare_ok
          (config_of
             [
               chat_snapshot provider_id
                 "@opencode/ai/providers/openai-compatible" ();
             ]
             ())
          (request provider_id "m")
      in
      check
        ("chat affinity catalog " ^ provider_id)
        (contains transport.body "\"prompt_cache_key\":\"ses_par79d\""))
    [
      "abliteration-ai"; "aihubmix"; "anyapi"; "auriko"; "edenai";
      "jalapeno"; "llama"; "morph"; "snowflake-cortex";
      "tencent-tokenhub"; "upstage";
    ];
  (* Generic chat: no key unless compatibility opts in. *)
  let transport =
    prepare_ok
      (config_of
         [ chat_snapshot "custom" "@opencode/ai/providers/openai-compatible" () ]
         ())
      (request "custom" "m")
  in
  check "generic chat no cache key" (not (has_cache_key transport));
  let transport =
    prepare_ok
      (config_of
         [
           chat_snapshot "custom" "@opencode/ai/providers/openai-compatible"
             ~settings:
               (base_settings
                  ~extra:[ ("supportsPromptCacheKey", json_bool true) ]
                  ())
             ();
         ]
         ())
      (request "custom" "m")
  in
  check "generic chat compatibility opt-in" (has_cache_key transport);
  (* Compatibility false and cache none suppress an affinity package. *)
  List.iter
    (fun extra ->
      let transport =
        prepare_ok
          (config_of
             [
               chat_snapshot "openrouter" "@opencode/ai/providers/openrouter"
                 ~settings:(base_settings ~extra ()) ();
             ]
             ())
          (request "openrouter" "m")
      in
      check "chat cache key suppressed" (not (has_cache_key transport)))
    [
      [ ("supportsPromptCacheKey", json_bool false) ];
      [ ("cache", json_bool false) ];
      [ ("cache", json_string "none") ];
    ];
  (* Affinity is the parent session, ses_ + 64 hex stripped. *)
  let hex_session = "ses_" ^ String.make 64 'a' in
  let transport =
    prepare_ok
      (config_of
         [ chat_snapshot "openrouter" "@opencode/ai/providers/openrouter" () ]
         ~parent_session_id:hex_session ())
      (request "openrouter" "m")
  in
  check "chat cache key parent affinity stripped"
    (contains transport.body
       ("\"prompt_cache_key\":\"" ^ String.make 64 'a' ^ "\""));
  (* --- Mistral: affinity by default, native key wins --- *)
  let mistral ?settings () =
    chat_snapshot "mistral" "@opencode/ai/providers/mistral" ?settings ()
  in
  let transport =
    prepare_ok (config_of [ mistral () ] ()) (request "mistral" "m")
  in
  check "mistral affinity key"
    (contains transport.body "\"prompt_cache_key\":\"ses_par79d\"");
  let transport =
    prepare_ok
      (config_of
         [
           mistral
             ~settings:
               (base_settings
                  ~extra:[ ("promptCacheKey", json_string "native-key") ]
                  ())
             ();
         ]
         ())
      (request "mistral" "m")
  in
  check "mistral native key wins"
    (contains transport.body "\"prompt_cache_key\":\"native-key\"");
  let transport =
    prepare_ok
      (config_of
         [
           mistral
             ~settings:
               (base_settings
                  ~extra:[ ("supportsPromptCacheKey", json_bool false) ]
                  ())
             ();
         ]
         ())
      (request "mistral" "m")
  in
  check "mistral suppressed" (not (has_cache_key transport));
  (* --- Responses routes send by default --- *)
  List.iter
    (fun (provider_id, package) ->
      let transport =
        prepare_ok
          (config_of [ chat_snapshot provider_id package () ] ())
          (request provider_id "m")
      in
      check
        ("responses affinity " ^ package)
        (contains transport.body "\"prompt_cache_key\":\"ses_par79d\""))
    [
      ("openai", "@opencode/ai/providers/openai");
      ("alibaba", "@opencode/ai/providers/alibaba/responses");
      ("meta", "@opencode/ai/providers/meta/responses");
      ("venice", "@opencode/ai/providers/venice/responses");
    ];
  let transport =
    prepare_ok
      (config_of
         [
           chat_snapshot "openai" "@opencode/ai/providers/openai"
             ~settings:
               (base_settings
                  ~extra:[ ("supportsPromptCacheKey", json_bool false) ]
                  ())
             ();
         ]
         ())
      (request "openai" "m")
  in
  check "responses suppressed" (not (has_cache_key transport));
  (* --- Venice chat: clamped affinity, suppression --- *)
  let venice ?settings () =
    chat_snapshot "venice" "@opencode/ai/providers/venice" ?settings ()
  in
  let transport =
    prepare_ok (config_of [ venice () ] ())
      (request ~session_id:hex_session "venice" "m")
  in
  check "venice affinity stripped"
    (contains transport.body
       ("\"prompt_cache_key\":\"" ^ String.make 64 'a' ^ "\""));
  let transport =
    prepare_ok
      (config_of
         [
           venice
             ~settings:
               (base_settings
                  ~extra:[ ("supportsPromptCacheKey", json_bool false) ]
                  ())
             ();
         ]
         ())
      (request "venice" "m")
  in
  check "venice suppressed" (not (has_cache_key transport));
  (* --- Cloudflare gateway chat: opt-in only --- *)
  let cloudflare ?settings () =
    make_snapshot ~id:"cloudflare-ai-gateway"
      ~package:"@opencode/ai/providers/cloudflare-ai-gateway"
      ~settings:
        (Option.value settings
           ~default:
             (json_object
                [
                  ("accountId", json_string "acct");
                  ("gatewayId", json_string "gw");
                  ("apiKey", json_string "cf-key");
                ]))
      [ make_model ~provider_id:"cloudflare-ai-gateway" ~id:"llama-x" () ]
  in
  let transport =
    prepare_ok (config_of [ cloudflare () ] ())
      (request "cloudflare-ai-gateway" "llama-x")
  in
  check "cloudflare chat no cache key" (not (has_cache_key transport));
  let transport =
    prepare_ok
      (config_of
         [
           cloudflare
             ~settings:
               (json_object
                  [
                    ("accountId", json_string "acct");
                    ("gatewayId", json_string "gw");
                    ("apiKey", json_string "cf-key");
                    ("supportsPromptCacheKey", json_bool true);
                  ])
             ();
         ]
         ())
      (request "cloudflare-ai-gateway" "llama-x")
  in
  check "cloudflare chat opt-in" (has_cache_key transport);
  (* --- compatibility round-trips through catalog JSON --- *)
  let model_json =
    Json.Object
      [
        ("id", json_string "m");
        ("providerID", json_string "custom");
        ("name", json_string "m");
        ( "compatibility",
          json_object [ ("supportsPromptCacheKey", json_bool true) ] );
        ("settings", json_object [ ("baseURL", json_string "https://x/v1") ]);
      ]
  in
  (match Models_catalog.model_of_json model_json with
   | None -> failwith "model_of_json"
   | Some model ->
       check "compatibility carried in settings"
         (RP.json_bool_field "supportsPromptCacheKey" model.settings
          = Some true);
       let encoded = Json.to_string (Models_catalog.model_to_json model) in
       check "compatibility re-emitted"
         (contains encoded "\"compatibility\":{\"supportsPromptCacheKey\":true}");
       check "settings stripped of compatibility"
         (not (contains encoded "\"settings\":{\"supportsPromptCacheKey\"")));
  print_endline "test_par79d ok"
