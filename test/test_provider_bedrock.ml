open Ocaml_opencode_lib

let field = Provider_openai.field
let string_field = Provider_openai.string_field
let event_types events = List.map Turn.event_type events

let () =
  (* SHA-256 / HMAC known vectors *)
  assert (
    Provider_bedrock.sha256_hex "abc"
    = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
  assert (
    Provider_bedrock.hex_of_raw
      (Provider_bedrock.hmac_sha256 ~key:(String.make 20 '\011') "Hi There")
    = "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7");
  (* region / bearer resolution *)
  assert (Provider_bedrock.resolve_region ~env:[] () = "us-east-1");
  assert (
    Provider_bedrock.resolve_region
      ~env:[ ("AWS_DEFAULT_REGION", "eu-west-1") ] ()
    = "eu-west-1");
  assert (
    Provider_bedrock.bearer_token ~mode:Provider_bedrock.Sigv4
      ~env:[ ("AWS_BEARER_TOKEN_BEDROCK", "tok") ] ()
    = None);
  (match
     Provider_bedrock.resolve_auth ~api_key:"k" ~mode:Provider_bedrock.Sigv4
       ~env:[] ()
   with
   | Error e ->
       assert (e.message = "Amazon Bedrock SigV4 auth does not accept apiKey")
   | Ok _ -> assert false);
  (match
     Provider_bedrock.resolve_auth ~env:[ ("AWS_BEARER_TOKEN_BEDROCK", "tok") ]
       ()
   with
   | Ok (Provider_bedrock.Bearer_auth "tok") -> ()
   | _ -> assert false);
  (* SigV4 signature shape, expected value computed independently *)
  let credentials =
    {
      Provider_bedrock.region = "us-east-1";
      access_key_id = "AKIDEXAMPLE";
      secret_access_key = "secretkey";
      session_token = Some "token123";
    }
  in
  let body_text =
    "{\"modelId\":\"anthropic.claude-sonnet-4-5-v1:0\",\"messages\":[]}"
  in
  let headers =
    Provider_bedrock.sigv4_headers
      ~url:
        (Provider_bedrock.base_url "us-east-1"
        ^ Provider_bedrock.path "anthropic.claude-sonnet-4-5-v1:0")
      ~body:body_text ~credentials ~datetime:"20261216T120000Z" ()
  in
  assert (
    List.assoc_opt "authorization" headers
    = Some
        "AWS4-HMAC-SHA256 \
         Credential=AKIDEXAMPLE/20261216/us-east-1/bedrock/aws4_request, \
         SignedHeaders=content-type;host;x-amz-date;x-amz-security-token, \
         Signature=ba3e82ab5f98ef64cc93a55cc7f34bfc1c49b164db2bbbb4dcc2e31afc4f5268");
  assert (
    Provider_bedrock.path "anthropic.claude-sonnet-4-5-v1:0"
    = "/model/anthropic.claude-sonnet-4-5-v1%3A0/converse-stream");
  (* request body lowering *)
  let request =
    {
      (Provider_bedrock.default_request
         ~model:"anthropic.claude-sonnet-4-5-v1:0"
         [
           Provider_bedrock.User "hi";
           Provider_bedrock.Assistant
             {
               text = "calling";
               reasoning = Some "think";
               signature = Some "sig";
               redacted = None;
               tool_calls =
                 [
                   {
                     Provider_openai.id = "tool_1";
                     name = "read";
                     input =
                       Message.Object
                         [ ("path", Message.String "a.txt"); ("", Message.Int 1) ];
                     native = None;
                   };
                 ];
             };
           Provider_bedrock.Tool_result
             { id = "tool_1"; content = "ok"; json = None; is_error = false };
         ])
      with
      Provider_bedrock.system = [ "be brief" ];
      tools =
        [
          {
            Provider_openai.name = "read";
            description = "Read a file";
            input_schema = Message.Object [ ("type", Message.String "object") ];
            async_ = None;
            native = None;
          freeform = None;
          };
        ];
      tool_choice = Some Provider_bedrock.Required;
      max_tokens = Some 4096;
      temperature = Some 0.5;
      options =
        {
          Provider_bedrock.default_options with
          thinking = Some (Provider_bedrock.Thinking_enabled 2048);
          service_tier = Some "priority";
        };
    }
  in
  let body = Provider_bedrock.body request in
  assert (string_field "modelId" body = Some "anthropic.claude-sonnet-4-5-v1:0");
  (match field "messages" body with
   | Some (Message.Array [ _user; assistant; tool_result ]) ->
       let blocks =
         match field "content" assistant with
         | Some (Message.Array blocks) -> blocks
         | _ -> assert false
       in
       assert (List.length blocks = 3);
       let tool_use = List.nth blocks 2 in
       (match Option.bind (field "toolUse" tool_use) (field "input") with
        | Some (Message.Object [ ("path", Message.String "a.txt") ]) -> ()
        | _ -> assert false);
       (match field "content" tool_result with
        | Some (Message.Array [ block; cache_point ]) -> (
            (* auto cache policy: tail breakpoint cachePoint *)
            assert (field "cachePoint" cache_point <> None);
            match field "toolResult" block with
            | Some result ->
                assert (string_field "status" result = Some "success")
            | None -> assert false)
        | _ -> assert false)
   | _ -> assert false);
  (match field "toolConfig" body with
   | Some config ->
       assert (field "toolChoice" config <> None)
   | None -> assert false);
  (match field "additionalModelRequestFields" body with
   | Some additional -> (
       match field "thinking" additional with
       | Some thinking ->
           assert (Provider_openai.int_field "budget_tokens" thinking = Some 2048)
       | None -> assert false)
   | None -> assert false);
  (* effort field per model family *)
  let effort_body model =
    Provider_bedrock.body
      {
        (Provider_bedrock.default_request ~model
           [ Provider_bedrock.User "hi" ])
        with
        Provider_bedrock.options =
          {
            Provider_bedrock.default_options with
            effort = Some "high";
          };
      }
  in
  (match field "additionalModelRequestFields" (effort_body "openai.gpt-oss-120b") with
   | Some additional ->
       assert (string_field "reasoning_effort" additional = Some "high")
   | None -> assert false);
  (* event-stream framing + event mapping, mock fixture *)
  let frame event_type payload =
    Provider_bedrock.encode_frame
      ~headers:
        [ (":message-type", "event"); (":event-type", event_type) ]
      payload
  in
  let stream =
    String.concat ""
      [
        frame "messageStart" "{\"role\":\"assistant\"}";
        frame "contentBlockDelta"
          "{\"contentBlockIndex\":0,\"delta\":{\"reasoningContent\":{\"text\":\"hm\",\"signature\":\"sig1\"}}}";
        frame "contentBlockStop" "{\"contentBlockIndex\":0}";
        frame "contentBlockDelta"
          "{\"contentBlockIndex\":1,\"delta\":{\"text\":\"hello\"}}";
        frame "contentBlockStop" "{\"contentBlockIndex\":1}";
        frame "contentBlockStart"
          "{\"contentBlockIndex\":2,\"start\":{\"toolUse\":{\"toolUseId\":\"t1\",\"name\":\"read\"}}}";
        frame "contentBlockDelta"
          "{\"contentBlockIndex\":2,\"delta\":{\"toolUse\":{\"input\":\"{\\\"path\\\":\\\"a\\\"}\"}},\"p\":1}";
        frame "contentBlockStop" "{\"contentBlockIndex\":2}";
        frame "messageStop" "{\"stopReason\":\"tool_use\"}";
        frame "metadata"
          "{\"usage\":{\"inputTokens\":10,\"outputTokens\":5,\"totalTokens\":17,\"cacheReadInputTokens\":2}}";
      ]
  in
  (match Provider_bedrock.parse_event_stream stream with
   | Error e -> failwith e.message
   | Ok events ->
       assert (
         event_types events
         = [
             "reasoning-start";
             "reasoning-delta";
             "reasoning-end";
             "text-start";
             "text-delta";
             "text-end";
             "tool-input-start";
             "tool-input-delta";
             "tool-input-end";
             "tool-call";
             "finish";
           ]);
       (match List.rev events with
        | Turn.Finish { finish; usage = Some usage; _ } :: _ ->
            assert (finish.reason = Turn.Tool_calls);
            assert (finish.raw = Some "tool_use");
            assert (usage.inputTokens = Some 12.0);
            assert (usage.nonCachedInputTokens = Some 10.0);
            assert (usage.cacheReadInputTokens = Some 2.0);
            assert (usage.totalTokens = Some 17.0)
        | _ -> assert false));
  (* split feeding across chunk boundaries *)
  let decoder = Provider_bedrock.create_frame_decoder () in
  let half = String.length stream / 2 in
  (match
     ( Provider_bedrock.feed_frames decoder (String.sub stream 0 half),
       Provider_bedrock.feed_frames decoder
         (String.sub stream half (String.length stream - half)) )
   with
   | Ok first, Ok second -> assert (List.length first + List.length second = 10)
   | _ -> assert false);
  assert (Provider_bedrock.finish_frames decoder = Ok []);
  (* CRC corruption is rejected *)
  let corrupted = Bytes.of_string stream in
  Bytes.set corrupted 20 'X';
  (match Provider_bedrock.parse_event_stream (Bytes.to_string corrupted) with
   | Error _ -> ()
   | Ok _ -> assert false);
  (* exception frame classification *)
  let exception_stream =
    Provider_bedrock.encode_frame
      ~headers:
        [
          (":message-type", "exception");
          (":exception-type", "throttlingException");
        ]
      "{\"message\":\"Too many tokens, please wait\"}"
  in
  (match Provider_bedrock.parse_event_stream exception_stream with
   | Error e -> assert (e.problem = "rate-limit")
   | Ok _ -> assert false);
  (* No shortcut table: exception type alone (no status/body) is
     Provider-unknown, as classifyProviderFailure decides. *)
  assert (
    (Provider_bedrock.classify ~message:"denied"
       ~code:"AccessDeniedException" ())
      .problem
    = "unknown");
  assert (
    Provider_bedrock.map_finish_reason "guardrail_intervened"
    = Turn.Content_filter);
  (* Vertex shapes *)
  assert (Provider_bedrock.Vertex.host "global" = "aiplatform.googleapis.com");
  assert (
    Provider_bedrock.Vertex.host "eu" = "aiplatform.eu.rep.googleapis.com");
  assert (
    Provider_bedrock.Vertex.host "us-central1"
    = "us-central1-aiplatform.googleapis.com");
  assert (
    Provider_bedrock.Vertex.gemini_path "gemini-2.5-pro"
    = "/models/gemini-2.5-pro:streamGenerateContent?alt=sse");
  assert (
    Provider_bedrock.Vertex.messages_path "claude-sonnet-4-5"
    = "/claude-sonnet-4-5:streamRawPredict");
  (match
     Provider_bedrock.Vertex.messages_base_url ~project:(Some "proj")
       ~location:"us-east5" ()
   with
   | Ok url ->
       assert (
         url
         = "https://us-east5-aiplatform.googleapis.com/v1/projects/proj/locations/us-east5/publishers/anthropic/models")
   | Error _ -> assert false);
  let vertex_body =
    Provider_bedrock.Vertex.messages_body
      (Provider_anthropic.default_request ~model:"claude-sonnet-4-5"
         [ Provider_anthropic.User "hi" ])
  in
  assert (field "model" vertex_body = None);
  assert (
    string_field "anthropic_version" vertex_body = Some "vertex-2023-10-16");
  (match
     Provider_bedrock.Vertex.resolve_auth ~api_key:"k" ~access_token:"t"
       ~env:[] ()
   with
   | Error e ->
       assert (
         e.message
         = "Google Vertex apiKey cannot be combined with accessToken or auth")
   | Ok _ -> assert false);
  (match
     Provider_bedrock.Vertex.resolve_auth ~project:"p"
       ~env:[ ("GOOGLE_VERTEX_API_KEY", "ambient") ] ()
   with
   | Ok Provider_bedrock.Vertex.Application_default_credentials -> ()
   | _ -> assert false);
  (match
     Provider_bedrock.Vertex.resolve_auth
       ~env:[ ("GOOGLE_VERTEX_API_KEY", "ambient") ] ()
   with
   | Ok (Provider_bedrock.Vertex.Express_api_key "ambient") -> ()
   | _ -> assert false);
  print_endline "test_provider_bedrock ok"
