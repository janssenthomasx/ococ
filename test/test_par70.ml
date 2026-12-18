open Ocaml_opencode_lib

module RR = Runner_routing
module RP = Runner_provider

let () = Unix.putenv "OPENCODE_TRANSPORT" "curl"

let check name condition =
  if not condition then failwith ("par70: " ^ name)

let contains = Provider_openai.contains_ci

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
              if
                i + 4 <= String.length text
                && String.sub text i 4 = "\r\n\r\n"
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
                       let line =
                         String.lowercase_ascii (String.trim line)
                       in
                       if
                         String.length line > 15
                         && String.sub line 0 15 = "content-length:"
                       then
                         int_of_string_opt
                           (String.trim
                              (String.sub line 15
                                 (String.length line - 15)))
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
      let sse frames =
        "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
        ^ String.concat ""
            (List.map (fun frame -> "data: " ^ frame ^ "\n\n") frames)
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
              if contains request "/interactions" then
                respond fd
                  (sse
                     [
                       {|{"event_type":"step.start","index":0,"step":{"type":"model_output"}}|};
                       {|{"event_type":"step.delta","index":0,"delta":{"type":"text","text":"interactions hi"}}|};
                       {|{"event_type":"step.stop","index":0}|};
                       {|{"event_type":"interaction.completed","interaction":{"id":"int_1","status":"completed","usage":{"total_input_tokens":3,"total_output_tokens":2,"total_tokens":5}}}|};
                     ])
              else if contains request "/chat/completions" then
                respond fd
                  (sse
                     [
                       {|{"choices":[{"delta":{"content":"chat hi"},"finish_reason":"stop"}],"usage":{"prompt_tokens":3,"completion_tokens":2,"total_tokens":5}}|};
                       "[DONE]";
                     ])
              else if contains request "/responses" then
                respond fd
                  (sse
                     [
                       {|{"type":"response.output_item.added","output_index":0,"item":{"type":"message","id":"msg_1","role":"assistant","content":[]}}|};
                       {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"responses hi"}|};
                       {|{"type":"response.output_item.done","output_index":0,"item":{"type":"message","id":"msg_1","role":"assistant","content":[{"type":"output_text","text":"responses hi"}]}}|};
                       {|{"type":"response.completed","response":{"id":"resp_1","output":[],"usage":{"input_tokens":3,"output_tokens":2,"total_tokens":5}}}|};
                     ])
              else if contains request "/messages" then
                respond fd
                  (sse
                     [
                       {|{"type":"message_start","message":{"usage":{"input_tokens":3,"output_tokens":0}}}|};
                       {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}|};
                       {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"messages hi"}}|};
                       {|{"type":"content_block_stop","index":0}|};
                       {|{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":2}}|};
                       {|{"type":"message_stop"}|};
                     ])
              else
                respond fd
                  "HTTP/1.1 404 Not Found\r\ncontent-length: 0\r\n\r\n"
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

let make_model ~provider_id ~id ?model_id () =
  {
    Models_catalog.id;
    model_id = Option.value model_id ~default:id;
    provider_id;
    canonical = None;
    type_ = "chat";
    family = None;
    name = id;
    package = None;
    settings = None;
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

let make_snapshot ~id ~package ?settings models =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider id) with
        activation = Models_catalog.Auto;
        package;
        settings;
      };
    models;
    environment = [];
  }

let request ?(history = [ Message.user "hello" ]) provider_id id :
    Session_runner.request =
  {
    session_id = "ses_par70";
    agent = Agent.default_info "build";
    model = { Message.id; providerID = provider_id; variant = None };
    step = 1;
    attempt = 1;
    last_step = false;
    system = [ "system prompt" ];
    history;
  }

let text_of_events events = Turn.text (Turn.fold events)
let str value = Json.String value
let obj fields = Json.Object fields

let () =
  check "google interactions package"
    (RR.route_of_package "@opencode/ai/providers/google/interactions"
     = Some RR.Google_interactions);
  check "vertex interactions package"
    (RR.route_of_package "@opencode/ai/providers/google-vertex/interactions"
     = Some RR.Vertex_interactions);
  check "venice package"
    (RR.route_of_package "@opencode/ai/providers/venice"
     = Some RR.Venice_chat);
  check "venice legacy package"
    (RR.route_of_package "venice-ai-sdk-provider" = Some RR.Venice_chat);
  check "venice responses package"
    (RR.route_of_package "@opencode/ai/providers/venice/responses"
     = Some RR.Venice_responses);
  check "workers package"
    (RR.route_of_package "@opencode/ai/providers/cloudflare-workers-ai"
     = Some RR.Cloudflare_workers_chat);
  check "gateway openai model"
    (RR.route_of_package_model "@opencode/ai/providers/cloudflare-ai-gateway"
       "openai/gpt-x"
     = Some RR.Cloudflare_gateway_responses);
  check "gateway anthropic model"
    (RR.route_of_package_model "@opencode/ai/providers/cloudflare-ai-gateway"
       "anthropic/claude-x"
     = Some RR.Cloudflare_gateway_messages);
  check "gateway workers model"
    (RR.route_of_package_model "ai-gateway-provider" "workers-ai/llama"
     = Some RR.Cloudflare_gateway_chat);
  let capture = Filename.temp_file "par70-capture-" ".txt" in
  Sys.remove capture;
  let pid, port = start_server capture in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.kill pid Sys.sigkill with _ -> ());
      (try ignore (Unix.waitpid [] pid) with _ -> ());
      (try Unix.unlink capture with _ -> ()))
    (fun () ->
      let base = Printf.sprintf "http://127.0.0.1:%d" port in
      let catalog =
        [
          make_snapshot ~id:"google"
            ~package:"@opencode/ai/providers/google/interactions"
            ~settings:
              (obj
                 [
                   ("baseURL", str (base ^ "/g/v1beta"));
                   ("apiKey", str "goog-key");
                 ])
            [ make_model ~provider_id:"google" ~id:"gemini-x" () ];
          make_snapshot ~id:"vertex-int"
            ~package:"@opencode/ai/providers/google-vertex/interactions"
            ~settings:
              (obj
                 [
                   ("accessToken", str "oauth-token");
                   ("project", str "proj");
                   ("location", str "us-central1");
                   ("serviceTier", str "priority");
                 ])
            [ make_model ~provider_id:"vertex-int" ~id:"gemini-x" () ];
          make_snapshot ~id:"vertex-express"
            ~package:"@opencode/ai/providers/google-vertex/interactions"
            ~settings:
              (obj
                 [
                   ("apiKey", str "express-key");
                   ("location", str "eu");
                 ])
            [ make_model ~provider_id:"vertex-express" ~id:"gemini-x" () ];
          make_snapshot ~id:"venice" ~package:"@opencode/ai/providers/venice"
            ~settings:
              (obj
                 [
                   ("baseURL", str (base ^ "/venice/api/v1"));
                   ("apiKey", str "venice-key");
                   ( "queryParams",
                     obj [ ("deployment", str "private cloud") ] );
                 ])
            [ make_model ~provider_id:"venice" ~id:"llama-x" () ];
          make_snapshot ~id:"venice-resp"
            ~package:"@opencode/ai/providers/venice/responses"
            ~settings:
              (obj
                 [
                   ("baseURL", str (base ^ "/venice/api/v1"));
                   ("apiKey", str "venice-key");
                 ])
            [ make_model ~provider_id:"venice-resp" ~id:"llama-x" () ];
          make_snapshot ~id:"cloudflare-workers-ai"
            ~package:"@opencode/ai/providers/cloudflare-workers-ai"
            ~settings:
              (obj
                 [
                   ("accountId", str "acct 1");
                   ("apiKey", str "cf-key");
                   ("gatewayId", str "ignored");
                 ])
            [
              make_model ~provider_id:"cloudflare-workers-ai" ~id:"llama-x"
                ();
            ];
          make_snapshot ~id:"cf-workers-live"
            ~package:"@opencode/ai/providers/cloudflare-workers-ai"
            ~settings:
              (obj
                 [
                   ("baseURL", str (base ^ "/cf/v1"));
                   ("apiKey", str "cf-key");
                 ])
            [ make_model ~provider_id:"cf-workers-live" ~id:"llama-x" () ];
          make_snapshot ~id:"cloudflare-ai-gateway"
            ~package:"@opencode/ai/providers/cloudflare-ai-gateway"
            ~settings:
              (obj
                 [
                   ("accountId", str "acct");
                   ("gatewayId", str " gw ");
                   ("apiKey", str "cf-key");
                   ("cacheTtl", Json.Number "300");
                   ("skipCache", Json.Bool true);
                 ])
            [
              make_model ~provider_id:"cloudflare-ai-gateway" ~id:"gpt-x"
                ~model_id:"openai/gpt-x" ();
              make_model ~provider_id:"cloudflare-ai-gateway" ~id:"claude-x"
                ~model_id:"anthropic/claude-haiku-4.5" ();
              make_model ~provider_id:"cloudflare-ai-gateway" ~id:"llama-x"
                ~model_id:"workers-ai/@cf/meta/llama-x" ();
              make_model ~provider_id:"cloudflare-ai-gateway" ~id:"other-x"
                ~model_id:"other-x" ();
            ];
          make_snapshot ~id:"cf-gateway-live"
            ~package:"@opencode/ai/providers/cloudflare-ai-gateway"
            ~settings:
              (obj
                 [
                   ("baseURL", str (base ^ "/cfg/v1"));
                   ("apiKey", str "cf-key");
                   ("gatewayId", str "gw");
                 ])
            [
              make_model ~provider_id:"cf-gateway-live" ~id:"gpt-x"
                ~model_id:"openai/gpt-x" ();
              make_model ~provider_id:"cf-gateway-live" ~id:"claude-x"
                ~model_id:"anthropic/claude-x" ();
              make_model ~provider_id:"cf-gateway-live" ~id:"llama-x"
                ~model_id:"workers-ai/llama-x" ();
            ];
          make_snapshot ~id:"cf-missing"
            ~package:"@opencode/ai/providers/cloudflare-workers-ai"
            ~settings:(obj [ ("apiKey", str "cf-key") ])
            [ make_model ~provider_id:"cf-missing" ~id:"llama-x" () ];
          make_snapshot ~id:"cfg-missing"
            ~package:"@opencode/ai/providers/cloudflare-ai-gateway"
            ~settings:(obj [ ("apiKey", str "cf-key") ])
            [ make_model ~provider_id:"cfg-missing" ~id:"llama-x" () ];
        ]
      in
      let env = [ ("HOME", "/nonexistent-par70-home") ] in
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
      let resolve_ok name provider_id id =
        match RR.resolve config (request provider_id id) with
        | Ok resolved -> resolved
        | Error error -> failwith (name ^ ": " ^ error.error.message)
      in
      stream_ok "google interactions stream" "google" "gemini-x"
        "interactions hi";
      stream_ok "venice chat stream" "venice" "llama-x" "chat hi";
      stream_ok "venice responses stream" "venice-resp" "llama-x"
        "responses hi";
      stream_ok "cloudflare workers stream" "cf-workers-live" "llama-x"
        "chat hi";
      stream_ok "cloudflare gateway responses stream" "cf-gateway-live"
        "gpt-x" "responses hi";
      stream_ok "cloudflare gateway messages stream" "cf-gateway-live"
        "claude-x" "messages hi";
      stream_ok "cloudflare gateway chat stream" "cf-gateway-live" "llama-x"
        "chat hi";
      (* Vertex Interactions resolve: OAuth project URL + alt=sse +
         service-tier route header; Express key location URL. *)
      let vertex = resolve_ok "vertex resolve" "vertex-int" "gemini-x" in
      check "vertex interactions url"
        (vertex.url
         = "https://us-central1-aiplatform.googleapis.com/v1beta1/projects/proj/locations/us-central1/interactions?alt=sse");
      check "vertex service tier header"
        (List.assoc_opt "x-vertex-ai-llm-shared-request-type"
           vertex.route_headers
         = Some "priority");
      let express =
        resolve_ok "vertex express resolve" "vertex-express" "gemini-x"
      in
      check "vertex express url"
        (express.url
         = "https://aiplatform.eu.rep.googleapis.com/v1beta1/locations/eu/interactions?alt=sse");
      (* Cloudflare resolve shapes. *)
      let workers =
        resolve_ok "workers resolve" "cloudflare-workers-ai" "llama-x"
      in
      check "workers url"
        (workers.url
         = "https://api.cloudflare.com/client/v4/accounts/acct%201/ai/v1/chat/completions");
      check "workers require content" workers.require_assistant_content;
      check "workers no gateway header"
        (List.assoc_opt "cf-aig-gateway-id" workers.route_headers = None);
      let gateway_openai =
        resolve_ok "gateway openai resolve" "cloudflare-ai-gateway" "gpt-x"
      in
      check "gateway openai url"
        (gateway_openai.url
         = "https://gateway.ai.cloudflare.com/v1/acct/gw/openai/responses");
      check "gateway openai wire model"
        (gateway_openai.wire_model_id = "gpt-x");
      check "gateway openai no gateway id header"
        (List.assoc_opt "cf-aig-gateway-id" gateway_openai.route_headers
         = None);
      check "gateway cache ttl header"
        (List.assoc_opt "cf-aig-cache-ttl" gateway_openai.route_headers
         = Some "300");
      (match gateway_openai.auth with
       | Provider_transport.Api_key { header; prefix; key } ->
           check "gateway cf-aig auth"
             (header = "cf-aig-authorization" && prefix = "Bearer "
              && key = "cf-key")
       | _ -> failwith "gateway cf-aig auth: wrong auth");
      let gateway_anthropic =
        resolve_ok "gateway anthropic resolve" "cloudflare-ai-gateway"
          "claude-x"
      in
      check "gateway anthropic url"
        (gateway_anthropic.url
         = "https://gateway.ai.cloudflare.com/v1/acct/gw/anthropic/v1/messages");
      check "gateway anthropic wire model"
        (gateway_anthropic.wire_model_id = "claude-haiku-4-5");
      let gateway_workers =
        resolve_ok "gateway workers resolve" "cloudflare-ai-gateway" "llama-x"
      in
      check "gateway workers url"
        (gateway_workers.url
         = "https://api.cloudflare.com/client/v4/accounts/acct/ai/v1/chat/completions");
      check "gateway workers wire model"
        (gateway_workers.wire_model_id = "@cf/meta/llama-x");
      check "gateway workers gateway id"
        (List.assoc_opt "cf-aig-gateway-id" gateway_workers.route_headers
         = Some "gw");
      check "gateway workers require content"
        gateway_workers.require_assistant_content;
      let gateway_custom =
        resolve_ok "gateway custom resolve" "cf-gateway-live" "gpt-x"
      in
      check "gateway custom keeps model"
        (gateway_custom.wire_model_id = "openai/gpt-x");
      check "gateway custom gateway id"
        (List.assoc_opt "cf-aig-gateway-id" gateway_custom.route_headers
         = Some "gw");
      (* Missing account errors keep the original wording. *)
      (match RR.resolve config (request "cf-missing" "llama-x") with
       | Ok _ -> failwith "workers missing account: resolved"
       | Error error ->
           check "workers missing account"
             (contains error.error.message
                "CloudflareWorkersAI.configure requires accountId unless \
                 baseURL is supplied"));
      (match RR.resolve config (request "cfg-missing" "llama-x") with
       | Ok _ -> failwith "gateway missing account: resolved"
       | Error error ->
           check "gateway missing account"
             (contains error.error.message
                "CloudflareAIGateway.configure requires accountId unless \
                 baseURL is supplied"));
      let captured = read_file capture in
      check "google auth header" (contains captured "x-goog-api-key: goog-key");
      check "google body store" (contains captured "\"store\":false");
      check "google system instruction"
        (contains captured "\"system_instruction\":");
      check "venice query params"
        (contains captured
           "/venice/api/v1/chat/completions?deployment=private+cloud");
      check "venice auth" (contains captured "authorization: Bearer venice-key");
      check "venice parameters"
        (contains captured "\"include_venice_system_prompt\":false");
      check "venice prompt cache key"
        (contains captured "\"prompt_cache_key\":\"ses_par70\"");
      check "venice max completion tokens"
        (contains captured "\"max_completion_tokens\"");
      check "cloudflare gateway id sent"
        (contains captured "cf-aig-gateway-id: gw");
      check "cloudflare custom model kept"
        (contains captured "\"model\":\"openai/gpt-x\"");
      check "cloudflare workers model stripped"
        (contains captured "\"model\":\"llama-x\"");
      print_endline "par70 ok")
