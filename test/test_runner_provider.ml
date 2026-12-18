open Ocaml_opencode_lib

module RP = Runner_provider

let check name condition =
  if not condition then failwith ("runner_provider: " ^ name)

let contains = Provider_openai.contains_ci

(* One forked loopback mock provider. The path selects the wire
   protocol/scenario; every request head+body is appended to the
   capture file. No real key is used anywhere. *)
let start_server capture_path =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "getsockname"
  in
  match Unix.fork () with
  | 0 ->
      let respond fd text =
        let rec go pos =
          if pos < String.length text then
            go
              (pos
              + Unix.write_substring fd text pos (String.length text - pos))
        in
        go 0
      in
      let read_request fd =
        let buf = Buffer.create 1024 in
        let chunk = Bytes.create 4096 in
        let rec go () =
          let text = Buffer.contents buf in
          let header_end =
            let rec find i =
              if i + 4 <= String.length text && String.sub text i 4 = "\r\n\r\n"
              then Some (i + 4)
              else if i < String.length text then find (i + 1)
              else None
            in
            find 0
          in
          match header_end with
          | Some body_start ->
              let head = String.sub text 0 body_start in
              let length =
                String.split_on_char '\n' head
                |> List.find_map (fun line ->
                       let line = String.lowercase_ascii (String.trim line) in
                       if
                         String.length line > 15
                         && String.sub line 0 15 = "content-length:"
                       then
                         int_of_string_opt
                           (String.trim
                              (String.sub line 15 (String.length line - 15)))
                       else None)
                |> Option.value ~default:0
              in
              if String.length text - body_start >= length then text
              else begin
                let n = Unix.read fd chunk 0 (Bytes.length chunk) in
                if n = 0 then text
                else begin
                  Buffer.add_subbytes buf chunk 0 n;
                  go ()
                end
              end
          | None ->
              let n = Unix.read fd chunk 0 (Bytes.length chunk) in
              if n = 0 then Buffer.contents buf
              else begin
                Buffer.add_subbytes buf chunk 0 n;
                go ()
              end
        in
        go ()
      in
      (try
         while true do
           let fd, _ = Unix.accept sock in
           (try
              let request = read_request fd in
              let oc =
                open_out_gen [ Open_append; Open_creat ] 0o600 capture_path
              in
              output_string oc request;
              output_string oc "\n---request---\n";
              close_out oc;
              if contains request "POST /rate/v1/chat/completions" then
                respond fd
                  ("HTTP/1.1 429 Too Many Requests\r\n"
                   ^ "content-type: application/json\r\n"
                   ^ "retry-after-ms: 1234\r\n\r\n"
                   ^ "{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}")
              else if contains request "POST /anthropic/v1/messages" then
                respond fd
                  ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                   ^ "event: message_start\n"
                   ^ "data: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":3,\"output_tokens\":0}}}\n\n"
                   ^ "event: content_block_start\n"
                   ^ "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n"
                   ^ "event: content_block_delta\n"
                   ^ "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"claude hi\"}}\n\n"
                   ^ "event: content_block_stop\n"
                   ^ "data: {\"type\":\"content_block_stop\",\"index\":0}\n\n"
                   ^ "event: message_delta\n"
                   ^ "data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":2}}\n\n"
                   ^ "event: message_stop\n"
                   ^ "data: {\"type\":\"message_stop\"}\n\n")
              else if contains request "POST /v1/chat/completions" then begin
                respond fd
                  "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n";
                if contains request "tool_call_id" then
                  respond fd
                    ("data: {\"choices\":[{\"delta\":{\"content\":\"done\"},\"finish_reason\":\"stop\"}]}\n\n"
                     ^ "data: [DONE]\n\n")
                else if contains request "read it" then
                  respond fd
                    ("data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"call1\",\"function\":{\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"hello.txt\\\"}\"}}]},\"finish_reason\":\"tool_calls\"}]}\n\n"
                     ^ "data: [DONE]\n\n")
                else
                  respond fd
                    ("data: {\"choices\":[{\"delta\":{\"reasoning_content\":\"thinking\"},\"finish_reason\":null}]}\n\n"
                     ^ "data: {\"choices\":[{\"delta\":{\"content\":\"hello\"},\"finish_reason\":\"stop\"}]}\n\n"
                     ^ "data: [DONE]\n\n")
              end
              else
                respond fd "HTTP/1.1 404 Not Found\r\ncontent-length: 0\r\n\r\n"
            with _ -> ());
           (try Unix.close fd with _ -> ())
         done
       with _ -> ());
      exit 0
  | pid ->
      Unix.close sock;
      (pid, port)

let read_file path =
  if not (Sys.file_exists path) then ""
  else
    let ic = open_in path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    text

let json_object fields = Json.Object fields
let json_string value = Json.String value

let make_model ~provider_id ~id ?model_id ?package ?settings ?(variants = [])
    ?(limit_output = 4096) () =
  {
    Models_catalog.id;
    model_id = Option.value model_id ~default:id;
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
          tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
      };
    variants;
    released = 1.;
    cost = [];
    status = "active";
    enabled = true;
    limit_context = 200_000;
    limit_input = None;
    speed = None;
    promotion = None;
    limit_output;
  }

let make_snapshot ~id ~package ?(activation = Models_catalog.Auto)
    ?settings ?headers ?body ?(environment = []) models =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider id) with
        activation;
        package;
        settings;
        headers;
        body;
      };
    models;
    environment;
  }

let request ?(model = { Message.id = ""; providerID = ""; variant = None })
    ?(agent = Agent.default_info "build") ?(history = []) () :
    Session_runner.request =
  {
    session_id = "ses_test";
    agent;
    model;
    step = 1;
    attempt = 1;
    last_step = false;
    system = [ "system prompt" ];
    history;
  }

let model_ref provider_id id ?variant () =
  { Message.id; providerID = provider_id; variant }

let () =
  let capture = Filename.temp_file "runner-provider-capture-" ".txt" in
  Sys.remove capture;
  let pid, port = start_server capture in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.kill pid Sys.sigkill with _ -> ());
      (try ignore (Unix.waitpid [] pid) with _ -> ());
      (try Unix.unlink capture with _ -> ()))
    (fun () ->
      let base = Printf.sprintf "http://127.0.0.1:%d" port in
      let gateway =
        make_snapshot ~id:"gateway"
          ~package:"@opencode/ai/providers/openai-compatible"
          ~settings:
            (json_object
               [
                 ("baseURL", json_string (base ^ "/v1"));
                 ("apiKey", json_string "settings-key");
               ])
          ~headers:[ ("x-provider", "gateway") ]
          ~environment:[ "GATEWAY_API_KEY" ]
          [
            make_model ~provider_id:"gateway" ~id:"fast" ~model_id:"wire-fast"
              ~variants:
                [
                  {
                    Models_catalog.id = "high";
                    settings =
                      Some
                        (json_object
                           [ ("reasoningEffort", json_string "high") ]);
                    headers = Some [ ("x-variant", "high") ];
                    body =
                      Some
                        (json_object
                           [ ("metadata", json_object [ ("tier", json_string "fast") ]) ]);
                  };
                ]
              ~limit_output:123 ();
            make_model ~provider_id:"gateway" ~id:"rate"
              ~settings:
                (json_object
                   [ ("baseURL", json_string (base ^ "/rate/v1")) ])
              ();
          ]
      in
      let anthropic =
        make_snapshot ~id:"anthropic"
          ~package:"@opencode/ai/providers/anthropic"
          ~settings:
            (json_object
               [ ("baseURL", json_string (base ^ "/anthropic/v1")) ])
          ~environment:[ "ANTHROPIC_API_KEY" ]
          [ make_model ~provider_id:"anthropic" ~id:"claude" () ]
      in
      let custom =
        make_snapshot ~id:"custom"
          ~package:"@ai-sdk/openai-compatible"
          ~activation:Models_catalog.Enabled
          ~settings:(json_object [ ("baseURL", json_string (base ^ "/v1")) ])
          [ make_model ~provider_id:"custom" ~id:"local" () ]
      in
      let unsupported =
        make_snapshot ~id:"responses"
          ~package:"@opencode/ai/providers/openai"
          ~environment:[ "RESPONSES_API_KEY" ]
          [ make_model ~provider_id:"responses" ~id:"resp" () ]
      in
      let unavailable =
        make_snapshot ~id:"offline"
          ~package:"@opencode/ai/providers/openai-compatible"
          ~settings:(json_object [ ("baseURL", json_string (base ^ "/v1")) ])
          ~environment:[ "OFFLINE_API_KEY" ]
          [ make_model ~provider_id:"offline" ~id:"model" () ]
      in
      let unresolved =
        make_snapshot ~id:"vars"
          ~package:"@opencode/ai/providers/openai-compatible"
          ~activation:Models_catalog.Enabled
          ~settings:
            (json_object
               [ ("baseURL", json_string "https://${MISSING_HOST}/v1") ])
          [ make_model ~provider_id:"vars" ~id:"model" () ]
      in
      let catalog =
        [ gateway; anthropic; custom; unsupported; unavailable; unresolved ]
      in
      let getenv = function
        | "GATEWAY_API_KEY" -> Some "env-key"
        | "RESPONSES_API_KEY" -> Some "resp-key"
        | _ -> None
      in
      (* Stored credential beats env and settings.apiKey. *)
      let credentials = Credential.create_store () in
      ignore
        (Credential.create credentials ~id:"cred_gateway"
           ~integration_id:"gateway"
           (Credential.Key { key = "stored-key"; metadata = None }));
      let config = RP.create ~catalog ~credentials ~getenv () in
      let agent =
        {
          (Agent.default_info "build") with
          Agent.request =
            {
              Agent.settings =
                json_object [ ("temperature", Json.Number "0.25") ];
              headers = [ ("x-agent", "build") ];
              body = json_object [ ("metadata", json_object [ ("agent", json_string "build") ]) ];
            };
        }
      in
      let req =
        request ~agent
          ~model:(model_ref "gateway" "fast" ~variant:"high" ())
          ~history:[ Message.user "hello" ]
          ()
      in
      let resolved, transport =
        match RP.prepare config req with
        | Ok pair -> pair
        | Error error -> failwith error.error.message
      in
      check "route" (resolved.route = RP.Openai_chat);
      check "url" (resolved.url = base ^ "/v1/chat/completions");
      check "stored credential wins"
        (resolved.auth_source = RP.Stored_credential "cred_gateway");
      check "credential id" (resolved.credential_id = Some "cred_gateway");
      check "variant header"
        (List.assoc_opt "x-variant" resolved.headers = Some "high");
      check "agent header"
        (List.assoc_opt "x-agent" resolved.headers = Some "build");
      check "wire model" (contains transport.body "\"model\":\"wire-fast\"");
      check "output limit" (contains transport.body "\"max_completion_tokens\":123");
      check "reasoning effort"
        (contains transport.body "\"reasoning_effort\":\"high\"");
      check "temperature" (contains transport.body "\"temperature\":0.25");
      check "body overlays merge"
        (contains transport.body "\"tier\":\"fast\""
        && contains transport.body "\"agent\":\"build\"");
      check "tool schema" (contains transport.body "\"name\":\"read\"");
      check "session header"
        (Provider_transport.header_value "x-opencode-session-id"
           transport.headers
         = Some "ses_test");
      (match Provider_transport.request_headers transport with
       | Ok headers ->
           check "bearer stored key"
             (Provider_transport.header_value "authorization" headers
              = Some "Bearer stored-key")
       | Error error -> failwith error.message);
      (* Env beats settings; settings is the fallback; enabled is keyless. *)
      let no_credentials = Credential.create_store () in
      let env_config = RP.create ~catalog ~credentials:no_credentials ~getenv () in
      (match RP.resolve env_config req with
       | Ok resolved ->
           check "env auth"
             (resolved.auth_source = RP.Environment "GATEWAY_API_KEY")
       | Error error -> failwith error.error.message);
      let settings_config =
        RP.create ~catalog ~credentials:no_credentials ~getenv:(fun _ -> None) ()
      in
      (match RP.resolve settings_config req with
       | Ok resolved ->
           check "settings auth" (resolved.auth_source = RP.Configured_settings)
       | Error error -> failwith error.error.message);
      (match
         RP.resolve settings_config
           (request ~model:(model_ref "custom" "local" ()) ())
       with
       | Ok resolved -> check "keyless" (resolved.auth_source = RP.Keyless)
       | Error error -> failwith error.error.message);
      (* Selection: agent model, then last history model, then configured. *)
      let agent_with_model =
        {
          (Agent.default_info "build") with
          Agent.model =
            Some
              {
                Model_ref.provider_id = "anthropic";
                model_id = "claude";
                variant = None;
              };
        }
      in
      (match
         RP.resolve
           (RP.create ~catalog ~credentials:no_credentials
              ~getenv:(function
                | "ANTHROPIC_API_KEY" -> Some "ant-env"
                | _ -> None)
              ())
           (request ~agent:agent_with_model ())
       with
       | Ok resolved -> check "agent model" (resolved.model.id = "claude")
       | Error error -> failwith error.error.message);
      let history =
        [
          Message.assistant_text ~agent:"build"
            ~model:(model_ref "gateway" "fast" ())
            "previous";
        ]
      in
      (match RP.resolve env_config (request ~history ()) with
       | Ok resolved -> check "last history model" (resolved.model.id = "fast")
       | Error error -> failwith error.error.message);
      let configured_config =
        RP.create ~catalog ~credentials:no_credentials ~getenv
          ~configured_model:
            { Model_ref.provider_id = "custom"; model_id = "local"; variant = None }
          ()
      in
      (match RP.resolve configured_config (request ()) with
       | Ok resolved -> check "configured model" (resolved.model.id = "local")
       | Error error -> failwith error.error.message);
      (* Resolution errors keep original wording. *)
      let expect_error name config req expected =
        match RP.resolve config req with
        | Error error -> check name (error.error.message = expected)
        | Ok _ -> failwith (name ^ ": resolved")
      in
      expect_error "unavailable" env_config
        (request ~model:(model_ref "offline" "model" ()) ())
        "Model unavailable: offline/model";
      expect_error "variant" config
        (request ~model:(model_ref "gateway" "fast" ~variant:"max" ()) ())
        "Variant unavailable for gateway/fast: max";
      expect_error "unsupported package" env_config
        (request ~model:(model_ref "responses" "resp" ()) ())
        "Unsupported package for responses/resp: \
         @opencode/ai/providers/openai";
      expect_error "unresolved variable" settings_config
        (request ~model:(model_ref "vars" "model" ()) ())
        "Cannot initialize vars/model: MISSING_HOST is required to resolve \
         the provider endpoint";
      expect_error "no model"
        (RP.create ~catalog:[] ~credentials:no_credentials ())
        (request ()) "No model is available for session ses_test";
      (* OpenAI stream through the provider seam. *)
      (match RP.provider config req with
       | Ok events ->
           check "openai events"
             (List.map Turn.event_type events
              = [
                  "reasoning-start";
                  "reasoning-delta";
                  "text-start";
                  "text-delta";
                  "reasoning-end";
                  "text-end";
                  "finish";
                ])
       | Error error -> failwith error.error.message);
      check "stored key sent" (contains (read_file capture) "Bearer stored-key");
      (* Anthropic stream, credential header, system and tool-result lowering. *)
      let anthropic_credentials = Credential.create_store () in
      ignore
        (Credential.create anthropic_credentials ~id:"cred_ant"
           ~integration_id:"anthropic"
           (Credential.Key { key = "ant-stored"; metadata = None }));
      let anthropic_config =
        RP.create ~catalog ~credentials:anthropic_credentials
          ~getenv:(fun _ -> None) ()
      in
      let tool_history =
        [
          Message.user "use the tool";
          Message.assistant ~agent:"build"
            ~model:(model_ref "anthropic" "claude" ())
            [
              Message.Tool
                {
                  id = "call1";
                  name = "read";
                  executed = None;
                  native = None;
                  state =
                    Message.Completed
                      {
                        input = [ ("path", Message.String "hello.txt") ];
                        content = [ Message.ToolText { text = "hello world" } ];
                        metadata = None;
                      };
                  time_created = 0L;
                  time_ran = Some 0L;
                  time_completed = Some 0L;
                };
            ];
        ]
      in
      (match
         RP.provider anthropic_config
           (request ~model:(model_ref "anthropic" "claude" ())
              ~history:tool_history ())
       with
       | Ok events ->
           check "anthropic events"
             (List.map Turn.event_type events
              = [ "text-start"; "text-delta"; "text-end"; "finish" ])
       | Error error -> failwith error.error.message);
      let captured = read_file capture in
      check "anthropic path" (contains captured "POST /anthropic/v1/messages");
      check "x-api-key sent" (contains captured "x-api-key: ant-stored");
      check "anthropic version" (contains captured "anthropic-version: 2023-06-01");
      check "system lowered" (contains captured "system prompt");
      check "tool result lowered"
        (contains captured "tool_result" && contains captured "hello world");
      (* Error classification mapping for runner retry + session errors. *)
      (match
         RP.provider config
           (request ~model:(model_ref "gateway" "rate" ())
              ~history:[ Message.user "hello" ] ())
       with
       | Error error ->
           check "rate type" (error.error.type_ = "rate-limit");
           check "rate session type"
             (RP.session_error_type error.error.type_
              = "provider.rate-limit");
           check "rate status" (error.error.status = Some 429);
           check "rate retryable" error.retryable;
           check "rate retry-after" (error.error.retryAfterMs = Some 1234)
       | Ok _ -> failwith "rate limit accepted");
      (* Full runner loop: model emits a read call, runner settles it,
         second provider step receives the tool result. *)
      let dir = Filename.temp_file "runner-provider" "" in
      Sys.remove dir;
      Unix.mkdir dir 0o755;
      let oc = open_out (Filename.concat dir "hello.txt") in
      output_string oc "hello world";
      close_out oc;
      let store = Session_store.create_store () in
      let session =
        match
          Session_store.create store
            ~model:(model_ref "gateway" "fast" ())
            ()
        with
        | Ok session -> session
        | Error _ -> assert false
      in
      let runner =
        Session_runner.create ~store
          ~agents:(Agent.registry_of (Agent.builtins ~home:"/home/test" ()))
          ~cwd:dir ~provider:(RP.provider config)
          ~sleep_ms:(fun _ -> ()) ()
      in
      (match
         Session_runner.prompt runner ~session_id:(Session.id session)
           "read it"
       with
       | Ok Session_runner.Succeeded -> ()
       | Ok _ -> failwith "runner did not succeed"
       | Error message -> failwith message);
      check "runner history"
        (List.map Message.type_name (Session.history session)
         = [ "user"; "assistant"; "assistant"; "idle" ]);
      let captured = read_file capture in
      check "tool result backfilled"
        (contains captured "tool_call_id" && contains captured "hello world");
      Sys.remove (Filename.concat dir "hello.txt");
      Unix.rmdir dir);
  print_endline "test_runner_provider ok"
