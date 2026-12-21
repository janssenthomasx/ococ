(* Oracle driver for runner_routing: real lib/runner_routing.ml
   compiled verbatim against scripted dependency stubs
   (tests/oracle_src). Cases mirror runner_routing_harness.sla. *)

module RR = Runner_routing
module RP = Runner_provider

let j text =
  match Json.parse text with
  | Ok value -> value
  | Error _ -> failwith ("bad fixture json: " ^ text)

let jo text = Some (j text)

(* ---- fixture state, reset per case ---- *)

let provider_id = ref "openai"
let model_id = ref "gpt-x"
let request_model_id = ref ""
let request_provider_id = ref ""
let model_package : string option ref = ref None
let provider_package = ref "@opencode-ai/ai/providers/openai"
let family : string option ref = ref None
let integration_id : string option ref = ref None
let activation = ref Models_catalog.Auto
let identity : string option ref = ref None
let environment : string list ref = ref []
let provider_settings : Json.t option ref = ref None
let provider_headers : (string * string) list option ref = ref None
let provider_body : Json.t option ref = ref None
let model_settings : Json.t option ref = ref None
let model_headers : (string * string) list option ref = ref None
let model_body : Json.t option ref = ref None
let variant : Models_catalog.variant option ref = ref None
let cap_tools = ref true
let cap_input : string list ref = ref [ "text" ]
let cap_temperature : bool option ref = ref None
let cap_reasoning_updates : bool option ref = ref None
let cap_block_binding : bool option ref = ref None
let cap_tools_async : bool option ref = ref None
let cap_freeform : string list option ref = ref None
let cap_tools_updates : string list ref = ref []
let cap_system_updates : bool option ref = ref None
let extra_models : Models_catalog.model_info list ref = ref []
let extra_snapshots : Models_catalog.snapshot list ref = ref []
let agent_id = ref "agent-1"
let agent_settings = ref (Json.Object [])
let agent_headers : (string * string) list ref = ref []
let agent_body = ref (Json.Object [])
let session_id = ref "ses_1"
let step = ref 1
let system : string list ref = ref [ "You are helpful." ]
let history : Message.t list ref = ref []
let tools : Provider_openai.tool list ref = ref []
let credentials : Credential.store ref = ref []
let request_kind = ref "chat"
let output_cap : int option ref = ref None
let config_timeouts : Provider_transport.timeouts option ref = ref None
let curl_path = ref "curl"
let parent_session_id : string option ref = ref None
let fork_session_id : string option ref = ref None
let identity_service : string option ref = ref None
let request_variant : string option ref = ref None

let reset () =
  Rrlog.reset ();
  provider_id := "openai";
  model_id := "gpt-x";
  request_model_id := "";
  request_provider_id := "";
  model_package := None;
  provider_package := "@opencode-ai/ai/providers/openai";
  family := None;
  integration_id := None;
  activation := Models_catalog.Auto;
  identity := None;
  environment := [];
  provider_settings := None;
  provider_headers := None;
  provider_body := None;
  model_settings := None;
  model_headers := None;
  model_body := None;
  variant := None;
  cap_tools := true;
  cap_input := [ "text" ];
  cap_temperature := None;
  cap_reasoning_updates := None;
  cap_block_binding := None;
  cap_tools_async := None;
  cap_freeform := None;
  cap_tools_updates := [];
  cap_system_updates := None;
  extra_models := [];
  extra_snapshots := [];
  agent_id := "agent-1";
  agent_settings := Json.Object [];
  agent_headers := [];
  agent_body := Json.Object [];
  session_id := "ses_1";
  step := 1;
  system := [ "You are helpful." ];
  history := [ Message.User { text = "hello" } ];
  tools := [];
  credentials := [];
  request_kind := "chat";
  output_cap := None;
  config_timeouts := None;
  curl_path := "curl";
  parent_session_id := None;
  fork_session_id := None;
  identity_service := None;
  request_variant := None

let queue name items = Rrlog.set_queue name items
let env name value = Rrlog.set_env name value
let fs path content =
  Rrlog.set_fs path content;
  (* shared-credentials reads the real filesystem in the oracle;
     the SLA side reads the injected fs table at the same path. *)
  let oc = open_out path in
  output_string oc content;
  close_out oc

(* ---- history builders ---- *)

let user text = Message.User { text }
let synthetic text = Message.Synthetic { text }
let system_msg text = Message.System { text }

let native_of text =
  match Rrlog.message_of_json (j text) with
  | Message.Object fields -> fields
  | _ -> []

let text_c ?native text = Message.Text { text; native }
let reasoning_c ?native text = Message.Reasoning { text; native }

let tool_c ?(executed = None) ?native ?(status = "completed")
    ?(input = Message.Object []) id name =
  Message.Tool { id; name; executed; native; state = { status; input } }

let compaction_c provider id encrypted text =
  Message.Compaction_part { provider; id; encrypted; text }

let assistant ?(agent = "agent-1") ?(provider = "") ?(model = "")
    ?(variant = None) content =
  Message.Assistant
    {
      agent;
      model =
        {
          id = (if model = "" then !model_id else model);
          providerID = (if provider = "" then !provider_id else provider);
          variant;
        };
      content;
    }

let location directory workspace =
  Message.LocationSwitched { location = { directory; workspaceID = workspace } }

let skill name text = Message.Skill { skill = name; name; text }

let shell command output background =
  Message.Shell
    {
      command;
      output = Option.map (fun output -> { Message.output }) output;
      background;
    }

let tool ?(description = "does things") ?(schema = "{\"type\":\"object\"}")
    ?native ?(async_ = None) name : Provider_openai.tool =
  {
    name;
    description;
    input_schema = Rrlog.message_of_json (j schema);
    async_;
    native = Option.map (fun text -> Rrlog.message_of_json (j text)) native;
  }

let cred_key ?(active = true) ?metadata id integration key : Credential.entry =
  {
    id;
    integration_id = integration;
    active;
    value =
      Credential.Key
        {
          key;
          metadata =
            Option.map
              (fun text ->
                match j text with Json.Object fields -> fields | _ -> [])
              metadata;
        };
  }

let cred_oauth ?(active = true) id integration access : Credential.entry =
  {
    id;
    integration_id = integration;
    active;
    value = Credential.OAuth { access };
  }

let cred_external ?(active = true) id integration value : Credential.entry =
  { id; integration_id = integration; active; value = Credential.External value }

let make_model () : Models_catalog.model_info =
  {
    id = !model_id;
    model_id = !model_id;
    provider_id = !provider_id;
    family = !family;
    package = !model_package;
    settings = !model_settings;
    headers = !model_headers;
    body = !model_body;
    capabilities =
      {
        tools = !cap_tools;
        input = !cap_input;
        temperature = !cap_temperature;
        reasoning_updates = !cap_reasoning_updates;
        reasoning_block_binding = !cap_block_binding;
        tools_async = !cap_tools_async;
        tools_freeform = !cap_freeform;
        tools_updates = !cap_tools_updates;
        system_updates = !cap_system_updates;
      };
    variants = (match !variant with Some v -> [ v ] | None -> []);
  }

let make_snapshot () : Models_catalog.snapshot =
  {
    provider =
      {
        id = !provider_id;
        integration_id = !integration_id;
        activation = !activation;
        package = !provider_package;
        settings = !provider_settings;
        headers = !provider_headers;
        body = !provider_body;
        identity = !identity;
      };
    models = make_model () :: !extra_models;
    environment = !environment;
  }

let make_config () : RP.config =
  {
    catalog = make_snapshot () :: !extra_snapshots;
    credentials = !credentials;
    getenv = Rrlog.getenv;
    tools = !tools;
    request_kind = !request_kind;
    output_cap = !output_cap;
    timeouts = !config_timeouts;
    curl_path = !curl_path;
    parent_session_id = !parent_session_id;
    fork_session_id = !fork_session_id;
    on_event =
      (fun event -> Rrlog.add ("event.config " ^ Turn.show event));
    identity_service = !identity_service;
    attachment_paths =
      (fun history ->
        Rrlog.logf "call.config.attachment_paths history=[%s]"
          (RP.show_history history);
        match Rrlog.pop "attachment_paths" with
        | Some item when Rrlog.starts_with "paths:" item ->
            let rest = Rrlog.drop_prefix "paths:" item in
            Some
              {
                Media_lowering.paths =
                  (if rest = "" then []
                   else
                     List.map
                       (fun pair ->
                         match String.split_on_char '=' pair with
                         | k :: rest -> (k, String.concat "=" rest)
                         | [] -> ("", ""))
                       (String.split_on_char ',' rest));
              }
        | _ -> None);
  }

let make_request () : Session_runner.request =
  {
    session_id = !session_id;
    agent =
      {
        id = !agent_id;
        request =
          {
            settings = !agent_settings;
            headers = !agent_headers;
            body = !agent_body;
          };
      };
    model =
      {
        id =
          (if !request_model_id = "" then !model_id else !request_model_id);
        providerID =
          (if !request_provider_id = "" then !provider_id
           else !request_provider_id);
        variant = !request_variant;
      };
    step = !step;
    system = !system;
    history = !history;
  }

(* ---- result shows ---- *)

let show_resolved (r : RR.resolved) =
  "route=" ^ RR.route_to_string r.route ^ " wire=" ^ Rrlog.esc r.wire_model_id
  ^ " base_url=" ^ Rrlog.esc r.base_url ^ " url=" ^ Rrlog.esc r.url
  ^ " auth=" ^ Provider_transport.show_auth r.auth ^ " auth_source="
  ^ RP.show_auth_source r.auth_source ^ " credential_id="
  ^ Rrlog.opt_s r.credential_id ^ " settings=" ^ Rrlog.j_opt_s r.settings
  ^ " headers=[" ^ Rrlog.pairs_s r.headers ^ "] route_headers=["
  ^ Rrlog.pairs_s r.route_headers ^ "] require="
  ^ Rrlog.bool_s r.require_assistant_content ^ " body_overlay="
  ^ Rrlog.j_opt_s r.body_overlay ^ " timeouts="
  ^ Provider_transport.show_timeouts r.timeouts ^ " bedrock="
  ^ (match r.bedrock_auth with
     | None -> "-"
     | Some plan -> Provider_bedrock.show_auth_plan plan)
  ^ " vertex="
  ^ (match r.vertex_auth with
     | None -> "-"
     | Some plan -> Provider_bedrock.Vertex.show_auth_plan plan)
  ^ " package=" ^ Rrlog.esc r.package ^ " variant="
  ^ (match r.variant with None -> "-" | Some v -> Rrlog.esc v.id)
  ^ " model=" ^ Rrlog.esc r.model.provider_id ^ "/"
  ^ Rrlog.esc r.model.model_id

let out line = print_endline ("result." ^ line)

let run_resolve () =
  match RR.resolve (make_config ()) (make_request ()) with
  | Ok resolved -> out ("ok resolved={" ^ show_resolved resolved ^ "}")
  | Error error -> out ("err error={" ^ Session_runner.show_error error ^ "}")

let run_credential_id () =
  out
    ("credential_id="
    ^ Rrlog.opt_s (RR.credential_id_of (make_config ()) (make_request ())))

let run_prepare () =
  match RR.prepare (make_config ()) (make_request ()) with
  | Ok (RR.Legacy (resolved, transport)) ->
      out
        ("ok legacy resolved={" ^ RP.show_resolved resolved
       ^ "} transport={" ^ Provider_transport.show_request transport ^ "}")
  | Ok (RR.Extended (resolved, transport)) ->
      out
        ("ok extended resolved={" ^ show_resolved resolved ^ "} transport={"
       ^ Provider_transport.show_request transport ^ "}")
  | Error error -> out ("err error={" ^ Session_runner.show_error error ^ "}")

let run_stream ?(include_raw = false) ?(callback = false) () =
  let on_event =
    if callback then
      Some (fun event -> Rrlog.add ("event.callback " ^ Turn.show event))
    else None
  in
  match RR.stream ?on_event ~include_raw (make_config ()) (make_request ()) with
  | Ok events ->
      out
        ("ok events=["
        ^ String.concat "," (List.map Turn.show events)
        ^ "]")
  | Error error -> out ("err error={" ^ Session_runner.show_error error ^ "}")

let run_compact retained =
  match
    RR.compact_native (make_config ()) (make_request ()) ~retained
  with
  | Ok (window, usage) ->
      out
        ("ok window=" ^ Rrlog.json_s (Message.Array window) ^ " usage="
        ^ (match usage with
           | None -> "-"
           | Some u ->
               string_of_int u.Turn.input ^ "/" ^ string_of_int u.Turn.output))
  | Error error -> out ("err error={" ^ Session_runner.show_error error ^ "}")

let run_route package model =
  out
    ("route="
    ^ (match RR.route_of_package_model package model with
       | None -> "-"
       | Some route -> RR.route_to_string route))

let run_body () =
  match RR.resolve (make_config ()) (make_request ()) with
  | Error error -> out ("err error={" ^ Session_runner.show_error error ^ "}")
  | Ok resolved -> (
      try
        let body = RR.body_of (make_config ()) (make_request ()) resolved in
        out ("ok body=" ^ Rrlog.json_s body)
      with Failure message -> out ("raised " ^ Rrlog.esc message))

let case name f =
  reset ();
  print_endline ("case." ^ name);
  (try f ()
   with Failure message -> out ("raised " ^ Rrlog.esc message));
  List.iter (fun line -> print_endline ("log." ^ line)) (Rrlog.dump ());
  let names = List.sort String.compare (Rrlog.queue_names ()) in
  List.iter
    (fun name ->
      let remaining = ref [] in
      let rec drain () =
        match Rrlog.pop name with
        | Some item ->
            remaining := item :: !remaining;
            drain ()
        | None -> ()
      in
      drain ();
      print_endline
        ("queue_left." ^ name ^ "=["
        ^ String.concat "," (List.map Rrlog.esc (List.rev !remaining))
        ^ "]"))
    names

let () =
  case "route_packages" (fun () ->
      List.iter
        (fun (package, model) -> run_route package model)
        [
          ("@opencode-ai/ai/providers/openai", "gpt-x");
          ("@opencode/ai/providers/openai", "gpt-x");
          ("@opencode-ai/ai/providers/openai-compatible-responses", "gpt-x");
          ("@opencode-ai/ai/providers/azure/responses", "gpt-x");
          ("@opencode-ai/ai/providers/xai/responses", "grok");
          ("@opencode-ai/ai/providers/google", "gemini-x");
          ("@opencode-ai/ai/providers/amazon-bedrock", "claude");
          ("@opencode-ai/ai/providers/amazon-bedrock-mantle", "anthropic.claude");
          ("@opencode-ai/ai/providers/amazon-bedrock-mantle", "openai.gpt-oss-120b");
          ("@opencode-ai/ai/providers/amazon-bedrock-mantle", "gpt-x");
          ("@opencode-ai/ai/providers/alibaba/responses", "qwen");
          ("@opencode-ai/ai/providers/meta", "llama");
          ("@opencode-ai/ai/providers/google/interactions", "gemini-x");
          ("@opencode-ai/ai/providers/venice", "llama");
          ("@opencode-ai/ai/providers/cloudflare-workers-ai", "@cf/meta/llama");
          ("@opencode-ai/ai/providers/cloudflare-ai-gateway", "openai/gpt-x");
          ("@opencode-ai/ai/providers/cloudflare-ai-gateway", "anthropic/claude");
          ("@opencode-ai/ai/providers/cloudflare-ai-gateway", "workers-ai/@cf/x");
          ("@opencode-ai/ai/providers/google-vertex", "gemini-x");
          ("@opencode-ai/ai/providers/google-vertex/messages", "claude");
          ("@opencode-ai/ai/providers/google-vertex/mistral", "mistral");
          ("@opencode-ai/ai/providers/google-vertex/responses", "gpt-x");
          ("@opencode-ai/ai/providers/google-vertex/interactions", "gemini-x");
          ("unknown-package", "gpt-x");
          ("", "gpt-x");
        ]);
  case "resolve_openai_env" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      run_resolve ());
  case "resolve_openai_no_key" (fun () -> run_resolve ());
  case "resolve_openai_settings_key" (fun () ->
      provider_settings := jo "{\"apiKey\":\"sk-settings\"}";
      run_resolve ());
  case "resolve_openai_base_required" (fun () ->
      provider_id := "custom";
      provider_package := "@opencode-ai/ai/providers/openai-compatible-responses";
      run_resolve ());
  case "resolve_openai_custom_base" (fun () ->
      provider_id := "custom";
      provider_package := "@opencode-ai/ai/providers/openai-compatible-responses";
      provider_settings :=
        jo "{\"baseURL\":\"https://example.com/v1/\",\"apiKey\":\"k\"}";
      run_resolve ());
  case "resolve_substitute_missing" (fun () ->
      provider_settings :=
        jo "{\"baseURL\":\"https://${MY_HOST}/v1\",\"apiKey\":\"k\"}";
      run_resolve ());
  case "resolve_substitute_env" (fun () ->
      provider_settings :=
        jo "{\"baseURL\":\"https://${MY_HOST}/v1\",\"apiKey\":\"k\"}";
      env "MY_HOST" "api.example.com";
      run_resolve ());
  case "resolve_variant" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      variant :=
        Some
          {
            id = "high";
            settings = jo "{\"reasoningEffort\":\"high\"}";
            headers = Some [ ("x-variant", "1") ];
            body = jo "{\"temperature\":0.5}";
          };
      request_variant := Some "high";
      run_resolve ());
  case "resolve_variant_unknown" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      request_variant := Some "nope";
      run_resolve ());
  case "resolve_variant_default" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      request_variant := Some "default";
      run_resolve ());
  case "resolve_unsupported_package" (fun () ->
      provider_package := "mystery-pkg";
      run_resolve ());
  case "resolve_no_package" (fun () ->
      provider_package := "";
      run_resolve ());
  case "resolve_stored_key" (fun () ->
      credentials := [ cred_key "cred-1" "openai" "sk-stored" ];
      run_resolve ());
  case "resolve_stored_oauth" (fun () ->
      credentials := [ cred_oauth "cred-1" "openai" "oauth-token" ];
      run_resolve ());
  case "resolve_stored_external" (fun () ->
      credentials := [ cred_external "cred-1" "openai" "ext" ];
      queue "cred_value" [ "external" ];
      run_resolve ());
  case "resolve_cred_value_error" (fun () ->
      credentials := [ cred_key "cred-1" "openai" "sk-stored" ];
      queue "cred_value" [ "err:provider.auth|nope" ];
      run_resolve ());
  case "resolve_keyless_explicit" (fun () ->
      provider_settings := jo "{\"apiKey\":false}";
      run_resolve ());
  case "resolve_keyless_enabled" (fun () ->
      activation := Models_catalog.Enabled;
      run_resolve ());
  case "resolve_identity_override" (fun () ->
      identity := Some "idp";
      identity_service := Some "svc";
      queue "identity" [ "override:tok-1" ];
      run_resolve ());
  case "resolve_identity_headers" (fun () ->
      identity := Some "idp";
      queue "identity" [ "headers:x-id=abc" ];
      env "OPENAI_API_KEY" "sk-test";
      run_resolve ());
  case "resolve_identity_error" (fun () ->
      identity := Some "idp";
      queue "identity" [ "err:identity failed" ];
      run_resolve ());
  case "resolve_gemini" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google";
      env "GEMINI_API_KEY" "g-key";
      run_resolve ());
  case "resolve_gemini_bearer" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google";
      provider_settings := jo "{\"authToken\":\"bearer-tok\"}";
      run_resolve ());
  case "resolve_alibaba" (fun () ->
      provider_id := "alibaba";
      model_id := "qwen-x";
      provider_package := "@opencode-ai/ai/providers/alibaba/responses";
      provider_settings := jo "{\"region\":\"ap-southeast-1\"}";
      env "DASHSCOPE_API_KEY" "d-key";
      run_resolve ());
  case "resolve_alibaba_no_region" (fun () ->
      provider_id := "alibaba";
      model_id := "qwen-x";
      provider_package := "@opencode-ai/ai/providers/alibaba/responses";
      run_resolve ());
  case "resolve_meta" (fun () ->
      provider_id := "meta";
      model_id := "llama-x";
      provider_package := "@opencode-ai/ai/providers/meta";
      env "META_API_KEY" "m-key";
      run_resolve ());
  case "resolve_google_interactions" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google/interactions";
      env "GOOGLE_API_KEY" "g-key";
      run_resolve ());
  case "resolve_google_ai_plan" (fun () ->
      provider_id := "google-ai-plan";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google/interactions";
      provider_settings := jo "{\"apiKey\":\"plan-key\"}";
      run_resolve ());
  case "resolve_venice_query" (fun () ->
      provider_id := "venice";
      model_id := "llama-x";
      provider_package := "@opencode-ai/ai/providers/venice";
      provider_settings :=
        jo "{\"queryParams\":{\"foo\":\"bar baz\",\"n\":3,\"skip\":true}}";
      env "VENICE_API_KEY" "v-key";
      run_resolve ());
  case "credential_id_openai" (fun () ->
      credentials := [ cred_key "cred-9" "openai" "sk-stored" ];
      run_credential_id ())

let () =
  case "resolve_bedrock_bearer" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      provider_settings := jo "{\"apiKey\":\"bedrock-key\"}";
      run_resolve ());
  case "resolve_bedrock_sigv4_env" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      env "AWS_ACCESS_KEY_ID" "AKID";
      env "AWS_SECRET_ACCESS_KEY" "secret";
      env "AWS_REGION" "eu-west-1";
      run_resolve ());
  case "resolve_bedrock_sigv4_apikey_error" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      provider_settings := jo "{\"auth\":\"sigv4\",\"apiKey\":\"k\"}";
      run_resolve ());
  case "resolve_bedrock_bearer_no_token" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      provider_settings := jo "{\"auth\":\"bearer\"}";
      run_resolve ());
  case "resolve_bedrock_shared_credentials" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      env "AWS_SHARED_CREDENTIALS_FILE" "rr-shared-credentials.ini";
      fs "rr-shared-credentials.ini"
        "[default]\naws_access_key_id = AKFILE\naws_secret_access_key = \
         filesecret\nregion = ap-south-1\n";
      run_resolve ());
  case "resolve_bedrock_default_chain" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      env "HOME" "/home/tester";
      run_resolve ());
  case "resolve_mantle_messages" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "anthropic.claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock-mantle";
      provider_settings := jo "{\"apiKey\":\"mantle-key\"}";
      run_resolve ());
  case "resolve_mantle_chat" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "openai.gpt-oss-120b";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock-mantle";
      provider_settings := jo "{\"apiKey\":\"mantle-key\"}";
      run_resolve ());
  case "resolve_cloudflare_workers" (fun () ->
      provider_id := "cloudflare-workers-ai";
      model_id := "@cf/meta/llama";
      provider_package := "@opencode-ai/ai/providers/cloudflare-workers-ai";
      provider_settings := jo "{\"accountId\":\"acct-1\"}";
      env "CLOUDFLARE_API_KEY" "cf-key";
      run_resolve ());
  case "resolve_cloudflare_workers_no_account" (fun () ->
      provider_id := "cloudflare-workers-ai";
      model_id := "@cf/meta/llama";
      provider_package := "@opencode-ai/ai/providers/cloudflare-workers-ai";
      run_resolve ());
  case "resolve_cloudflare_gateway_native_openai" (fun () ->
      provider_id := "cloudflare-ai-gateway";
      model_id := "openai/gpt-x";
      provider_package := "@opencode-ai/ai/providers/cloudflare-ai-gateway";
      provider_settings :=
        jo
          "{\"accountId\":\"acct-1\",\"gatewayId\":\"gw-1\",\"gatewayApiKey\":\"gw-key\"}";
      run_resolve ());
  case "resolve_cloudflare_gateway_native_anthropic" (fun () ->
      provider_id := "cloudflare-ai-gateway";
      model_id := "anthropic/claude.3.5";
      provider_package := "@opencode-ai/ai/providers/cloudflare-ai-gateway";
      provider_settings := jo "{\"accountId\":\"acct-1\"}";
      env "CLOUDFLARE_API_TOKEN" "cf-token";
      run_resolve ());
  case "resolve_cloudflare_gateway_chat_headers" (fun () ->
      provider_id := "cloudflare-ai-gateway";
      model_id := "workers-ai/@cf/meta/llama";
      provider_package := "@opencode-ai/ai/providers/cloudflare-ai-gateway";
      provider_settings :=
        jo
          "{\"accountId\":\"acct-1\",\"cacheTtl\":60,\"cacheKey\":\"ck\",\"skipCache\":true,\"metadata\":{\"team\":\"a\"}}";
      env "CF_AIG_TOKEN" "aig-token";
      run_resolve ());
  case "resolve_cloudflare_credential_metadata" (fun () ->
      provider_id := "cloudflare-ai-gateway";
      model_id := "openai/gpt-x";
      provider_package := "@opencode-ai/ai/providers/cloudflare-ai-gateway";
      credentials :=
        [
          cred_key ~metadata:"{\"accountId\":\"acct-meta\",\"gatewayId\":\"gw-meta\"}"
            "cred-1" "cloudflare-ai-gateway" "stored-key";
        ];
      run_resolve ());
  case "resolve_vertex_gemini_express" (fun () ->
      provider_id := "google-vertex";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex";
      provider_settings := jo "{\"apiKey\":\"vertex-key\"}";
      run_resolve ());
  case "resolve_vertex_gemini_project" (fun () ->
      provider_id := "google-vertex";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex";
      provider_settings :=
        jo "{\"project\":\"proj-1\",\"location\":\"us-central1\",\"accessToken\":\"tok\"}";
      run_resolve ());
  case "resolve_vertex_messages_oauth_only" (fun () ->
      provider_id := "google-vertex";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/messages";
      provider_settings := jo "{\"apiKey\":\"vertex-key\",\"project\":\"p\"}";
      run_resolve ());
  case "resolve_vertex_messages_adc" (fun () ->
      provider_id := "google-vertex";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/messages";
      provider_settings := jo "{\"project\":\"proj-1\"}";
      run_resolve ());
  case "resolve_vertex_responses" (fun () ->
      provider_id := "google-vertex";
      model_id := "gpt-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/responses";
      provider_settings :=
        jo "{\"project\":\"proj-1\",\"accessToken\":\"tok\"}";
      run_resolve ());
  case "resolve_vertex_interactions" (fun () ->
      provider_id := "google-vertex";
      model_id := "gemini-x";
      provider_package :=
        "@opencode-ai/ai/providers/google-vertex/interactions";
      provider_settings :=
        jo "{\"apiKey\":\"vertex-key\",\"serviceTier\":\"priority\"}";
      run_resolve ());
  case "resolve_vertex_no_project" (fun () ->
      provider_id := "google-vertex";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex";
      provider_settings := jo "{\"accessToken\":\"tok\"}";
      run_resolve ());
  case "resolve_timeouts" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_settings :=
        jo "{\"timeout\":120000,\"headerTimeout\":false,\"chunkTimeout\":0}";
      run_resolve ());
  case "resolve_headers_merge" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_headers := Some [ ("X-One", "provider"); ("x-two", "p2") ];
      model_headers := Some [ ("x-one", "model") ];
      agent_headers := [ ("x-three", "agent") ];
      run_resolve ())

let rich_history () =
  [
    system_msg "sys note";
    user "hello there";
    synthetic "synthetic note";
    assistant
      [
        reasoning_c ~native:(native_of "{\"openai\":{\"signature\":\"sig-1\"}}")
          "thinking";
        text_c "answer";
        tool_c ~status:"completed"
          ~input:(Message.Object [ ("q", Message.String "x") ])
          "call-1" "search";
        tool_c ~status:"pending" "call-2" "fetch";
      ];
    location "/tmp/work" (Some "ws-1");
    skill "review" "review this";
    shell "ls" (Some "file.txt") false;
    user "follow up";
  ]

let () =
  case "body_openai_responses" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      tools := [ tool "search"; tool "fetch" ];
      history := rich_history ();
      provider_settings :=
        jo
          "{\"temperature\":0.7,\"maxTokens\":1000,\"reasoningEffort\":\"high\",\"serviceTier\":\"flex\"}";
      agent_body := j "{\"topP\":0.9,\"customField\":1}";
      run_body ());
  case "body_openai_hosted" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      tools := [ tool "search" ];
      agent_body :=
        j
          "{\"hostedTools\":[{\"type\":\"web_search\",\"id\":\"h1\"}],\"tools\":[{\"type\":\"function\",\"name\":\"f\"}]}";
      queue "hosted_items" [ "[{\"id\":\"h1\"}]" ];
      run_body ());
  case "body_gemini" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google";
      env "GEMINI_API_KEY" "g-key";
      tools := [ tool "search" ];
      history := rich_history ();
      provider_settings := jo "{\"thinkingBudget\":512,\"topK\":40}";
      run_body ());
  case "body_bedrock" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      provider_settings :=
        jo "{\"apiKey\":\"bedrock-key\",\"thinkingBudget\":1024,\"cache\":{\"ttl\":\"5m\"}}";
      tools := [ tool "search" ];
      history := rich_history ();
      run_body ());
  case "body_mantle_chat" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "openai.gpt-oss-120b";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock-mantle";
      provider_settings := jo "{\"apiKey\":\"mantle-key\",\"seed\":7}";
      history := rich_history ();
      run_body ());
  case "body_mantle_messages" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "anthropic.claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock-mantle";
      provider_settings := jo "{\"apiKey\":\"mantle-key\"}";
      history := rich_history ();
      queue "effort_plan" [ "1|medium" ];
      run_body ());
  case "body_alibaba" (fun () ->
      provider_id := "alibaba";
      model_id := "qwen-x";
      provider_package := "@opencode-ai/ai/providers/alibaba/responses";
      provider_settings := jo "{\"region\":\"cn-beijing\",\"enableThinking\":true}";
      env "DASHSCOPE_API_KEY" "d-key";
      agent_body := j "{\"hostedTools\":[{\"type\":\"web_search\"}]}";
      history := rich_history ();
      run_body ());
  case "body_meta_responses" (fun () ->
      provider_id := "meta";
      model_id := "llama-x";
      provider_package := "@opencode-ai/ai/providers/meta";
      env "META_API_KEY" "m-key";
      tools := [ tool "search" ];
      history := rich_history ();
      run_body ());
  case "body_meta_messages" (fun () ->
      provider_id := "meta";
      model_id := "llama-x";
      provider_package := "@opencode-ai/ai/providers/meta/messages";
      env "META_API_KEY" "m-key";
      tools := [ tool "search" ];
      history := rich_history ();
      run_body ());
  case "body_vertex_mistral" (fun () ->
      provider_id := "google-vertex";
      model_id := "mistral-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/mistral";
      provider_settings :=
        jo "{\"project\":\"proj-1\",\"accessToken\":\"tok\",\"seed\":3}";
      history := rich_history ();
      run_body ());
  case "body_vertex_messages" (fun () ->
      provider_id := "google-vertex";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/messages";
      provider_settings :=
        jo "{\"project\":\"proj-1\",\"accessToken\":\"tok\"}";
      history := rich_history ();
      run_body ());
  case "body_google_interactions" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google/interactions";
      env "GOOGLE_API_KEY" "g-key";
      tools := [ tool "search" ];
      history := rich_history ();
      provider_settings :=
        jo
          "{\"safetySettings\":{\"HARM\":\"BLOCK_NONE\"},\"thinkingLevel\":\"low\"}";
      run_body ());
  case "body_google_hosted_rejected" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google/interactions";
      env "GOOGLE_API_KEY" "g-key";
      agent_body := j "{\"hostedTools\":[{\"type\":\"web_search\"}]}";
      run_body ());
  case "body_venice_chat" (fun () ->
      provider_id := "venice";
      model_id := "llama-x";
      provider_package := "@opencode-ai/ai/providers/venice";
      env "VENICE_API_KEY" "v-key";
      provider_settings :=
        jo
          "{\"veniceParameters\":{\"enableWebSearch\":\"on\",\"characterSlug\":\"sage\"},\"reasoning\":{\"effort\":\"low\",\"enabled\":true}}";
      history := rich_history ();
      run_body ());
  case "body_cloudflare_chat" (fun () ->
      provider_id := "cloudflare-workers-ai";
      model_id := "@cf/meta/llama";
      provider_package := "@opencode-ai/ai/providers/cloudflare-workers-ai";
      provider_settings := jo "{\"accountId\":\"acct-1\"}";
      env "CLOUDFLARE_API_KEY" "cf-key";
      history :=
        [
          user "hi";
          assistant
            [
              reasoning_c
                ~native:
                  (native_of
                     "{\"cloudflare-workers-ai\":{\"reasoningDetails\":[{\"x\":1}],\"reasoningField\":\"reasoning_content\",\"reasoningOpaque\":\"opaque\"}}")
                "thinking";
              text_c "answer";
            ];
          user "again";
        ];
      queue "body.openai"
        [
          "{\"model\":\"m\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"},{\"role\":\"assistant\",\"content\":null},{\"role\":\"user\",\"content\":\"again\"}]}";
        ];
      run_body ());
  case "body_cloudflare_gateway_messages" (fun () ->
      provider_id := "cloudflare-ai-gateway";
      model_id := "anthropic/claude.3.5";
      provider_package := "@opencode-ai/ai/providers/cloudflare-ai-gateway";
      provider_settings := jo "{\"accountId\":\"acct-1\"}";
      env "CLOUDFLARE_API_TOKEN" "cf-token";
      history := rich_history ();
      run_body ());
  case "body_persistent_truncation" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_settings :=
        jo
          "{\"experimental\":{\"persistentReasoning\":{\"deadline\":\"2027-01-01\"}},\"truncation\":\"auto\"}";
      run_body ());
  case "body_validate_hosted_fail" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      agent_body := j "{\"hostedTools\":[{\"type\":\"web_search\"}]}";
      queue "validate_hosted" [ "fail:hosted not allowed" ];
      run_body ());
  case "body_compaction_rejected_gemini" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google";
      env "GEMINI_API_KEY" "g-key";
      history :=
        [
          assistant
            [ compaction_c "google" (Some "c1") (Some "enc") (Some "sum") ];
        ];
      run_body ());
  case "body_title_kind" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      request_kind := "title";
      run_body ());
  case "body_output_cap" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      output_cap := Some 50;
      provider_settings := jo "{\"maxTokens\":1000}";
      run_body ());
  case "body_async_enabled" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      cap_tools_async := Some true;
      queue "async" [ "1" ];
      run_body ())

let () =
  case "prepare_openai" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      tools := [ tool "search" ];
      run_prepare ());
  case "prepare_legacy" (fun () ->
      provider_package := "legacy-pkg";
      queue "legacy_route" [ "openai_chat" ];
      run_prepare ());
  case "prepare_legacy_error" (fun () ->
      provider_package := "legacy-pkg";
      queue "legacy_route" [ "anthropic_messages" ];
      queue "prepare" [ "err:provider.auth|legacy denied" ];
      run_prepare ());
  case "prepare_bedrock_sigv4_sign" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      env "AWS_ACCESS_KEY_ID" "AKID";
      env "AWS_SECRET_ACCESS_KEY" "secret";
      run_prepare ());
  case "prepare_bedrock_sigv4_compress" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      env "AWS_ACCESS_KEY_ID" "AKID";
      env "AWS_SECRET_ACCESS_KEY" "secret";
      queue "encoding" [ "zstd" ];
      queue "compress" [ "some:zstd:COMPRESSED" ];
      run_prepare ());
  case "prepare_bedrock_chain_ok" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      env "HOME" "/home/tester";
      queue "aws_chain" [ "AKCHAIN|chainsecret|-" ];
      run_prepare ());
  case "prepare_bedrock_chain_fail" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      env "HOME" "/home/tester";
      queue "aws_chain" [ "none" ];
      run_prepare ());
  case "prepare_vertex_adc_ok" (fun () ->
      provider_id := "google-vertex";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/messages";
      provider_settings := jo "{\"project\":\"proj-1\"}";
      queue "google_adc" [ "adc-token" ];
      run_prepare ());
  case "prepare_vertex_adc_fail" (fun () ->
      provider_id := "google-vertex";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/messages";
      provider_settings := jo "{\"project\":\"proj-1\"}";
      queue "google_adc" [ "none" ];
      run_prepare ());
  case "prepare_cloudflare_strip_auth_headers" (fun () ->
      provider_id := "cloudflare-ai-gateway";
      model_id := "openai/gpt-x";
      provider_package := "@opencode-ai/ai/providers/cloudflare-ai-gateway";
      provider_settings :=
        jo "{\"accountId\":\"acct-1\",\"gatewayApiKey\":\"gw-key\"}";
      provider_headers :=
        Some
          [
            ("Authorization", "Bearer user");
            ("x-api-key", "user-key");
            ("x-keep", "yes");
          ];
      run_prepare ());
  case "prepare_media_window" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      history := [ user "one"; user "two"; user "three" ];
      queue "unsupported" [ "drop:1" ];
      queue "bound" [ "drop:1" ];
      run_prepare ());
  case "prepare_body_failure" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google/interactions";
      env "GOOGLE_API_KEY" "g-key";
      agent_body := j "{\"hostedTools\":[{\"type\":\"web_search\"}]}";
      run_prepare ());
  case "stream_openai_sse" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_settings := jo "{\"transport\":\"http\"}";
      queue "send_sse"
        [ "payload:{\"type\":\"response.output_text.delta\"}"; "payload:{\"type\":\"response.completed\"}" ];
      queue "step.responses" [ "ok:delta-1"; "fin:done-1" ];
      run_stream ~callback:true ());
  case "stream_openai_incomplete" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_settings := jo "{\"transport\":\"http\"}";
      queue "send_sse" [ "payload:chunk-a" ];
      queue "step.responses" [ "ok:delta-1" ];
      run_stream ());
  case "stream_openai_step_error" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_settings := jo "{\"transport\":\"http\"}";
      queue "send_sse" [ "info:500|x-req=abc"; "payload:bad-payload" ];
      queue "step.responses" [ "err:invalid-output|parse failed|500" ];
      run_stream ());
  case "stream_openai_transport_error" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_settings := jo "{\"transport\":\"http\"}";
      queue "send_sse" [ "err:network|connection reset|-" ];
      run_stream ());
  case "stream_openai_ws" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      queue "ws" [ "payload:ws-chunk"; "done" ];
      queue "step.responses" [ "fin:ws-done" ];
      run_stream ());
  case "stream_openai_ws_fallback" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      queue "ws" [ "fallback" ];
      queue "send_sse" [ "payload:http-chunk" ];
      queue "step.responses" [ "fin:http-done" ];
      run_stream ());
  case "stream_openai_ws_failed" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      queue "ws" [ "failed:network|ws down|-" ];
      run_stream ());
  case "stream_gemini_continuation" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google";
      env "GEMINI_API_KEY" "g-key";
      queue "send_sse"
        [
          "payload:{\"candidates\":[{\"continuationToken\":\"tok-1\",\"finishReason\":\"CONTINUATION\"}]}";
          "ok";
          "payload:{\"candidates\":[{\"finishReason\":\"STOP\"}]}";
        ];
      queue "step.gemini" [ "ok:g-1"; "fin:g-2" ];
      run_stream ());
  case "stream_gemini_no_token" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google";
      env "GEMINI_API_KEY" "g-key";
      queue "send_sse"
        [ "payload:{\"candidates\":[{\"finishReason\":\"CONTINUATION\"}]}" ];
      queue "step.gemini" [ "ok:g-1" ];
      run_stream ());
  case "stream_bedrock_frames" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock";
      provider_settings := jo "{\"apiKey\":\"bedrock-key\"}";
      queue "send_stream" [ "chunk:frame-a"; "chunk:frame-b" ];
      queue "step.bedrock" [ "ok:b-1"; "ok:b-2" ];
      queue "finish.bedrock" [ "fin:b-done" ];
      run_stream ());
  case "stream_vertex_messages" (fun () ->
      provider_id := "google-vertex";
      model_id := "claude-x";
      provider_package := "@opencode-ai/ai/providers/google-vertex/messages";
      provider_settings :=
        jo "{\"project\":\"proj-1\",\"accessToken\":\"tok\"}";
      queue "send_sse" [ "payload:{\"type\":\"message_start\"}" ];
      queue "step.anthropic" [ "ok:v-1" ];
      run_stream ());
  case "stream_google_continuation" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google/interactions";
      env "GOOGLE_API_KEY" "g-key";
      queue "send_sse"
        [
          "payload:{\"event_type\":\"interaction.created\",\"interaction\":{\"id\":\"int-1\"}}";
          "payload:{\"event_type\":\"interaction.status_update\",\"status\":\"requires_continuation\",\"continuation_token\":\"tok-9\"}";
          "ok";
          "payload:{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"int-1\",\"status\":\"completed\"}}";
        ];
      queue "step.google" [ "ok:created"; "ok:status"; "fin:completed" ];
      run_stream ());
  case "stream_google_invalid_event" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google/interactions";
      env "GOOGLE_API_KEY" "g-key";
      queue "send_sse" [ "payload:not-json" ];
      run_stream ());
  case "stream_venice_chat" (fun () ->
      provider_id := "venice";
      model_id := "llama-x";
      provider_package := "@opencode-ai/ai/providers/venice";
      env "VENICE_API_KEY" "v-key";
      queue "send_sse" [ "payload:venice-chunk"; "payload:[DONE]" ];
      queue "step.venice" [ "ok:ven-1"; "ok:ven-2" ];
      queue "finish.venice" [ "fin:ven-done" ];
      run_stream ());
  case "stream_cloudflare_chat_decorate" (fun () ->
      provider_id := "cloudflare-workers-ai";
      model_id := "@cf/meta/llama";
      provider_package := "@opencode-ai/ai/providers/cloudflare-workers-ai";
      provider_settings := jo "{\"accountId\":\"acct-1\"}";
      env "CLOUDFLARE_API_KEY" "cf-key";
      queue "send_sse"
        [
          "payload:{\"choices\":[{\"delta\":{\"reasoning_details\":[{\"x\":1}],\"reasoning_content\":\"opaque-text\"}}]}";
        ];
      queue "step.openai" [ "ok:reasoning_end:r1:thinking" ];
      queue "finish.openai" [ "fin:cf-done" ];
      run_stream ());
  case "stream_mantle_chat_transport" (fun () ->
      provider_id := "amazon-bedrock";
      model_id := "openai.gpt-oss-120b";
      provider_package := "@opencode-ai/ai/providers/amazon-bedrock-mantle";
      provider_settings := jo "{\"apiKey\":\"mantle-key\"}";
      queue "stream_openai" [ "ev:mantle-1,mantle-2" ];
      run_stream ());
  case "stream_meta_messages" (fun () ->
      provider_id := "meta";
      model_id := "llama-x";
      provider_package := "@opencode-ai/ai/providers/meta/messages";
      env "META_API_KEY" "m-key";
      queue "send_sse" [ "payload:meta-chunk" ];
      queue "step.meta_messages" [ "fin:meta-done" ];
      run_stream ());
  case "stream_media_recovery" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      provider_settings := jo "{\"transport\":\"http\"}";
      queue "send_sse"
        [ "err:network|first fails|-"; "payload:retry-chunk" ];
      queue "step.responses" [ "fin:recovered" ];
      queue "record_failure" [ "1" ];
      run_stream ());
  case "stream_legacy" (fun () ->
      provider_package := "legacy-pkg";
      queue "legacy_route" [ "openai_chat" ];
      queue "stream" [ "ev:legacy-1,legacy-2"; "ok" ];
      run_stream ~callback:true ());
  case "compact_trigger" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      queue "can_compact" [ "1" ];
      queue "compact" [ "trigger:chk-1|enc-1|100|20" ];
      run_compact [ Message.Object [ ("role", Message.String "user") ] ]);
  case "compact_endpoint" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      queue "compact" [ "endpoint:summary one;summary two|90|10" ];
      run_compact []);
  case "compact_error" (fun () ->
      env "OPENAI_API_KEY" "sk-test";
      queue "compact" [ "error:invalid-request|compact denied" ];
      run_compact []);
  case "compact_unsupported_route" (fun () ->
      provider_id := "google";
      model_id := "gemini-x";
      provider_package := "@opencode-ai/ai/providers/google";
      env "GEMINI_API_KEY" "g-key";
      run_compact []);
  case "compact_legacy_unsupported" (fun () ->
      provider_package := "legacy-pkg";
      queue "legacy_route" [ "openai_chat" ];
      run_compact []);
  case "compact_azure" (fun () ->
      provider_id := "azure";
      provider_package := "@opencode-ai/ai/providers/azure/responses";
      provider_settings :=
        jo "{\"baseURL\":\"https://azure.example.com\",\"apiKey\":\"az-key\"}";
      queue "can_compact" [ "1" ];
      run_compact [])
