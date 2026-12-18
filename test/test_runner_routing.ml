open Ocaml_opencode_lib

module RR = Runner_routing
module RP = Runner_provider

(* Loopback mock: explicit curl transport, or the free-model
   cases refuse curl fallback when no sqrequest sits beside the
   test binary (CI) and never reach the mock. *)
let () = Unix.putenv "OPENCODE_TRANSPORT" "curl"

let check name condition =
  if not condition then failwith ("runner_routing: " ^ name)

let contains = Provider_openai.contains_ci

(* Forked loopback mock; path prefix selects the wire protocol.
   Every request head+body is appended to the capture file. *)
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
      let frame event_type payload =
        Provider_bedrock.encode_frame
          ~headers:[ (":message-type", "event"); (":event-type", event_type) ]
          payload
      in
      let bedrock_stream =
        String.concat ""
          [
            frame "messageStart" "{\"role\":\"assistant\"}";
            frame "contentBlockDelta"
              "{\"contentBlockIndex\":0,\"delta\":{\"text\":\"bedrock hi\"}}";
            frame "contentBlockStop" "{\"contentBlockIndex\":0}";
            frame "messageStop" "{\"stopReason\":\"end_turn\"}";
            frame "metadata"
              "{\"usage\":{\"inputTokens\":4,\"outputTokens\":2,\"totalTokens\":6}}";
          ]
      in
      let gemini_sse =
        "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"gemini hi\"}]},\"finishReason\":\"STOP\"}],\"usageMetadata\":{\"promptTokenCount\":3,\"candidatesTokenCount\":2,\"totalTokenCount\":5}}\n\n"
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
              if contains request "POST /free/v1/responses" then
                (* Gateway free-usage refusal behind a proxy CONNECT
                   block, exactly as curl -i prints it. *)
                respond fd
                  ("HTTP/1.1 200 Connection established\r\n\r\n"
                   ^ "HTTP/1.1 429 Too Many Requests\r\n"
                   ^ "content-type: application/json\r\n\r\n"
                   ^ "{\"type\":\"error\",\"error\":{\"type\":\"FreeUsageLimitError\",\"message\":\"Free usage limit reached. Free models work in OpenCode (https://opencode.ai); subscribe to OpenCode Go to keep going: https://opencode.ai/go\"}}")
              else if contains request "POST /freegem/" then
                respond fd
                  ("HTTP/1.1 200 Connection established\r\n\r\n"
                   ^ "HTTP/1.1 429 Too Many Requests\r\n"
                   ^ "content-type: application/json\r\n\r\n"
                   ^ "{\"type\":\"error\",\"error\":{\"type\":\"FreeUsageLimitError\",\"message\":\"Free usage limit reached.\"}}")
              else if contains request "POST /err/v1/responses" then
                respond fd
                  ("HTTP/1.1 429 Too Many Requests\r\n"
                   ^ "content-type: application/json\r\n"
                   ^ "retry-after-ms: 1234\r\n\r\n"
                   ^ "{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}")
              else if contains request "POST /resp/v1/responses" then
                respond fd
                  ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                   ^ "data: {\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"content\":[]}}\n\n"
                   ^ "data: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"responses hi\"}\n\n"
                   ^ "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"responses hi\"}]}}\n\n"
                   ^ "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"output\":[],\"usage\":{\"input_tokens\":3,\"output_tokens\":2,\"total_tokens\":5}}}\n\n")
              else if contains request ":streamGenerateContent" then
                if contains request "/inc/" then
                  respond fd
                    ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                     ^ "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"partial\"}]}}]}\n\n")
                else
                  respond fd
                    ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                     ^ gemini_sse)
              else if contains request "/converse-stream" then
                respond fd
                  ("HTTP/1.1 200 OK\r\n"
                   ^ "content-type: application/vnd.amazon.eventstream\r\n\r\n"
                   ^ bedrock_stream)
              else if contains request ":streamRawPredict" then
                respond fd
                  ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                   ^ "event: message_start\n"
                   ^ "data: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":3,\"output_tokens\":0}}}\n\n"
                   ^ "event: content_block_start\n"
                   ^ "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n"
                   ^ "event: content_block_delta\n"
                   ^ "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"vertex hi\"}}\n\n"
                   ^ "event: content_block_stop\n"
                   ^ "data: {\"type\":\"content_block_stop\",\"index\":0}\n\n"
                   ^ "event: message_delta\n"
                   ^ "data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":2}}\n\n"
                   ^ "event: message_stop\n"
                   ^ "data: {\"type\":\"message_stop\"}\n\n")
              else if contains request "POST /legacy/v1/chat/completions" then
                respond fd
                  ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                   ^ "data: {\"choices\":[{\"delta\":{\"content\":\"legacy hi\"},\"finish_reason\":\"stop\"}]}\n\n"
                   ^ "data: [DONE]\n\n")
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

let make_model ~provider_id ~id ?model_id ?package ?settings () =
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

let make_snapshot ~id ~package ?(settings : Json.t option) ?(environment = [])
    models =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider id) with
        activation = Models_catalog.Auto;
        package;
        settings;
      };
    models;
    environment;
  }

let request provider_id id : Session_runner.request =
  {
    session_id = "ses_routing";
    agent = Agent.default_info "build";
    model = { Message.id; providerID = provider_id; variant = None };
    step = 1;
    attempt = 1;
    last_step = false;
    system = [ "system prompt" ];
    history = [ Message.user "hello" ];
  }

let text_of_events events = Turn.text (Turn.fold events)

let () =
  (* package routing table *)
  check "responses package"
    (RR.route_of_package "@opencode/ai/providers/openai/responses"
     = Some RR.Openai_responses);
  check "compatible responses package"
    (RR.route_of_package "@opencode-ai/ai/providers/openai-compatible-responses"
     = Some RR.Openai_responses);
  check "aisdk openai package"
    (RR.route_of_package "aisdk:@ai-sdk/openai" = Some RR.Openai_responses);
  check "google package"
    (RR.route_of_package "@opencode/ai/providers/google" = Some RR.Gemini);
  check "bedrock package"
    (RR.route_of_package "aisdk:@ai-sdk/amazon-bedrock"
     = Some RR.Bedrock_converse);
  check "vertex package"
    (RR.route_of_package "@opencode/ai/providers/google-vertex"
     = Some RR.Vertex_gemini);
  check "vertex messages package"
    (RR.route_of_package "@opencode/ai/providers/google-vertex/messages"
     = Some RR.Vertex_messages);
  check "vertex responses package"
    (RR.route_of_package "@opencode/ai/providers/google-vertex/responses"
     = Some RR.Vertex_responses);
  check "chat package stays legacy"
    (RR.route_of_package "@opencode/ai/providers/openai-compatible" = None);
  let capture = Filename.temp_file "runner-routing-capture-" ".txt" in
  Sys.remove capture;
  let pid, port = start_server capture in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.kill pid Sys.sigkill with _ -> ());
      (try ignore (Unix.waitpid [] pid) with _ -> ());
      (try Unix.unlink capture with _ -> ()))
    (fun () ->
      let base = Printf.sprintf "http://127.0.0.1:%d" port in
      let settings fields = json_object fields in
      let catalog =
        [
          make_snapshot ~id:"openai"
            ~package:"@opencode/ai/providers/openai/responses"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/resp/v1"));
                   ("apiKey", json_string "resp-key");
                 ])
            [ make_model ~provider_id:"openai" ~id:"gpt-x" () ];
          make_snapshot ~id:"limited"
            ~package:"@opencode/ai/providers/openai/responses"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/err/v1"));
                   ("apiKey", json_string "err-key");
                 ])
            [ make_model ~provider_id:"limited" ~id:"gpt-x" () ];
          make_snapshot ~id:"opencode"
            ~package:"aisdk:@ai-sdk/openai"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/free/v1"));
                   ("apiKey", json_string "public");
                 ])
            [ make_model ~provider_id:"opencode" ~id:"muse-ember-1.1-free" () ];
          make_snapshot ~id:"google-free"
            ~package:"@opencode/ai/providers/google"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/freegem/v1beta"));
                   ("apiKey", json_string "public");
                 ])
            [ make_model ~provider_id:"google-free" ~id:"gemini-free" () ];
          make_snapshot ~id:"google" ~package:"@opencode/ai/providers/google"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/gem/v1beta"));
                   ("apiKey", json_string "gem-key");
                 ])
            [ make_model ~provider_id:"google" ~id:"gemini-x" () ];
          make_snapshot ~id:"google-inc"
            ~package:"@opencode/ai/providers/google"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/inc/v1beta"));
                   ("apiKey", json_string "gem-key");
                 ])
            [ make_model ~provider_id:"google-inc" ~id:"gemini-x" () ];
          make_snapshot ~id:"amazon-bedrock"
            ~package:"@opencode/ai/providers/amazon-bedrock"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/bed"));
                   ("apiKey", json_string "bed-key");
                   ("region", json_string "eu-west-1");
                 ])
            [
              make_model ~provider_id:"amazon-bedrock" ~id:"claude-x"
                ~model_id:"anthropic.claude-x" ();
            ];
          make_snapshot ~id:"bedrock-sigv4"
            ~package:"@opencode/ai/providers/amazon-bedrock"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/bed2"));
                   ("auth", json_string "sigv4");
                   ("region", json_string "us-east-1");
                   ( "credentials",
                     json_object
                       [
                         ("accessKeyId", json_string "AKIDEXAMPLE");
                         ("secretAccessKey", json_string "secret-example");
                       ] );
                 ])
            [
              make_model ~provider_id:"bedrock-sigv4" ~id:"claude-x"
                ~model_id:"anthropic.claude-x" ();
            ];
          make_snapshot ~id:"bedrock-chain"
            ~package:"@opencode/ai/providers/amazon-bedrock"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/bed3"));
                   ("profile", json_string "missing-profile");
                 ])
            [ make_model ~provider_id:"bedrock-chain" ~id:"claude-x" () ];
          make_snapshot ~id:"google-vertex"
            ~package:"@opencode/ai/providers/google-vertex"
            ~settings:
              (settings
                 [
                   ( "baseURL",
                     json_string (base ^ "/vx/v1/publishers/google") );
                   ("apiKey", json_string "vx-key");
                 ])
            [ make_model ~provider_id:"google-vertex" ~id:"gemini-x" () ];
          make_snapshot ~id:"vertex-msg"
            ~package:"@opencode/ai/providers/google-vertex/messages"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/vm"));
                   ("accessToken", json_string "oauth-token");
                   ("project", json_string "proj");
                   ("location", json_string "us-central1");
                 ])
            [
              make_model ~provider_id:"vertex-msg" ~id:"claude-x"
                ~model_id:"claude-x@20250101" ();
            ];
          make_snapshot ~id:"vertex-msg-key"
            ~package:"@opencode/ai/providers/google-vertex/messages"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/vm"));
                   ("apiKey", json_string "vx-key");
                   ("project", json_string "proj");
                 ])
            [ make_model ~provider_id:"vertex-msg-key" ~id:"claude-x" () ];
          make_snapshot ~id:"vertex-adc"
            ~package:"@opencode/ai/providers/google-vertex"
            ~settings:
              (settings
                 [
                   ("project", json_string "proj");
                   ("location", json_string "us-central1");
                 ])
            [ make_model ~provider_id:"vertex-adc" ~id:"gemini-x" () ];
          make_snapshot ~id:"gateway"
            ~package:"@opencode/ai/providers/openai-compatible"
            ~settings:
              (settings
                 [
                   ("baseURL", json_string (base ^ "/legacy/v1"));
                   ("apiKey", json_string "legacy-key");
                 ])
            [ make_model ~provider_id:"gateway" ~id:"fast" () ];
          make_snapshot ~id:"mystery"
            ~package:"@opencode/ai/providers/mystery"
            ~settings:(settings [ ("apiKey", json_string "k") ])
            [ make_model ~provider_id:"mystery" ~id:"x" () ];
        ]
      in
      let env = [ ("HOME", "/nonexistent-runner-routing-home") ] in
      let config =
        RP.create ~catalog ~credentials:(Credential.create_store ())
          ~getenv:(fun name -> List.assoc_opt name env)
          ()
      in
      let stream_ok name provider_id id expected =
        match RR.stream config (request provider_id id) with
        | Ok events -> check name (text_of_events events = expected)
        | Error error -> failwith (name ^ ": " ^ error.error.message)
      in
      stream_ok "responses stream" "openai" "gpt-x" "responses hi";
      stream_ok "gemini stream" "google" "gemini-x" "gemini hi";
      stream_ok "bedrock bearer stream" "amazon-bedrock" "claude-x"
        "bedrock hi";
      stream_ok "bedrock sigv4 stream" "bedrock-sigv4" "claude-x"
        "bedrock hi";
      stream_ok "vertex gemini stream" "google-vertex" "gemini-x"
        "gemini hi";
      stream_ok "vertex messages stream" "vertex-msg" "claude-x" "vertex hi";
      stream_ok "legacy delegation" "gateway" "fast" "legacy hi";
      (* error mapping *)
      (match RR.stream config (request "limited" "gpt-x") with
       | Ok _ -> failwith "rate limit: streamed"
       | Error error ->
           check "rate limit type" (error.error.type_ = "rate-limit");
           check "rate limit retryable" error.retryable;
           check "rate limit retry-after"
             (error.error.retryAfterMs = Some 1234));
      (* free-usage refusal on Responses and Gemini routes maps to
         the original wording, not incomplete-stream *)
      let free_limit name provider_id id =
        match RR.stream config (request provider_id id) with
        | Ok _ -> failwith (name ^ ": streamed")
        | Error error ->
            check (name ^ " type") (error.error.type_ = "provider.free-limit");
            check (name ^ " message")
              (error.error.message
               = "Free usage limit reached. Connect a provider or \
                  subscribe to OpenCode Go to keep going, or switch \
                  models.");
            check (name ^ " status") (error.error.status = Some 429);
            check (name ^ " not retryable") (not error.retryable)
      in
      free_limit "responses free limit" "opencode" "muse-ember-1.1-free";
      free_limit "gemini free limit" "google-free" "gemini-free";
      (match RR.stream config (request "google-inc" "gemini-x") with
       | Ok _ -> failwith "incomplete: streamed"
       | Error error ->
           check "incomplete type" (error.error.type_ = "incomplete-stream"));
      (match RR.prepare config (request "vertex-msg-key" "claude-x") with
       | Ok _ -> failwith "vertex oauth only: prepared"
       | Error error ->
           check "vertex oauth only"
             (contains error.error.message "does not support API keys"));
      (match RR.prepare config (request "vertex-adc" "gemini-x") with
       | Ok _ -> failwith "vertex adc: prepared"
       | Error error -> check "vertex adc" (error.error.type_ = "provider.auth"));
      (match RR.prepare config (request "bedrock-chain" "claude-x") with
       | Ok _ -> failwith "bedrock chain: prepared"
       | Error error ->
           check "bedrock chain" (error.error.type_ = "provider.auth"));
      (match RR.stream config (request "mystery" "x") with
       | Ok _ -> failwith "unsupported: streamed"
       | Error error ->
           check "unsupported wording"
             (error.error.message
              = "Unsupported package for mystery/x: \
                 @opencode/ai/providers/mystery"));
      (* captured wire shapes *)
      let captured = read_file capture in
      check "responses path" (contains captured "POST /resp/v1/responses");
      check "responses auth"
        (contains captured "authorization: Bearer resp-key");
      check "responses body model" (contains captured "\"model\":\"gpt-x\"");
      check "responses prompt cache key"
        (contains captured "\"prompt_cache_key\":\"ses_routing\"");
      check "gemini path"
        (contains captured
           "POST /gem/v1beta/models/gemini-x:streamGenerateContent?alt=sse");
      check "gemini auth" (contains captured "x-goog-api-key: gem-key");
      check "gemini system instruction"
        (contains captured "\"systemInstruction\"");
      check "bedrock path"
        (contains captured
           "POST /bed/model/anthropic.claude-x/converse-stream");
      check "bedrock bearer" (contains captured "authorization: Bearer bed-key");
      check "bedrock body modelId"
        (contains captured "\"modelId\":\"anthropic.claude-x\"");
      check "bedrock sigv4"
        (contains captured
           "authorization: AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/");
      check "bedrock sigv4 scope"
        (contains captured "/us-east-1/bedrock/aws4_request");
      check "vertex gemini path"
        (contains captured
           "POST /vx/v1/publishers/google/models/gemini-x:streamGenerateContent?alt=sse");
      check "vertex gemini auth" (contains captured "x-goog-api-key: vx-key");
      check "vertex messages path"
        (contains captured "POST /vm/claude-x@20250101:streamRawPredict");
      check "vertex messages auth"
        (contains captured "authorization: Bearer oauth-token");
      check "vertex messages version"
        (contains captured "\"anthropic_version\":\"vertex-2023-10-16\"");
      check "vertex messages no model field"
        (not (contains captured "\"model\":\"claude-x@20250101\"")));
  print_endline "test_runner_routing ok"
