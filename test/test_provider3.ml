(* Provider remaining wiring: classify rawBody/http/retryAfter
   feeding, decision + embedding route selection, ChatGPT zstd
   default, Vertex Mistral route. No network. *)

open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let assert_true name value =
  if not value then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let () =
  (* classify: raw body code buried in envelope classifies even
     when the message alone would not *)
  let body =
    {|{"error":{"code":"context_length_exceeded","message":"bad request"}}|}
  in
  let classified =
    Provider_openai.classify ~message:"bad request" ~status:400
      ~raw_body:body ~url:"https://api.example/v1/chat"
      ~headers:[ ("x-should-retry", "false") ] ()
  in
  assert_eq "rawBody classify" "context-overflow" classified.problem;
  (* transport error_of_response feeds body + retry-after *)
  let error =
    Provider_transport.error_of_response ~url:"https://api.example/v1/chat"
      ~status:429
      ~headers:[ ("retry-after", "7"); ("x-should-retry", "true") ]
      {|{"error":{"message":"slow down","code":"rate_limit_exceeded"}}|}
  in
  assert_eq "transport problem" "rate-limit" error.problem;
  assert_true "retry-after fed" (error.retry_after_ms = Some 7000);
  assert_true "retryable" error.retryable;
  (* decision routes exist for every decision provider *)
  List.iter
    (fun provider ->
      assert_true
        ("decision route " ^ provider)
        (List.exists
           (fun (route : Provider_media.route) ->
             route.kind = Provider_media.Decision
             && route.provider = provider)
           Provider_media.routes))
    [
      "openai";
      "google";
      "cloudflare-workers-ai";
      "typesafe-ai";
      "baseten";
      "openrouter";
      "vercel-ai-gateway";
    ];
  List.iter
    (fun provider ->
      assert_true
        ("embedding route " ^ provider)
        (List.exists
           (fun (route : Provider_media.route) ->
             route.kind = Provider_media.Embedding
             && route.provider = provider)
           Provider_media.routes))
    [ "openai"; "google"; "google-vertex"; "cohere"; "openrouter"; "vercel-ai-gateway" ];
  (* Vertex Mistral package routes *)
  assert_true "vertex mistral route"
    (Runner_routing.route_of_package
       "@opencode/ai/providers/google-vertex/mistral"
     = Some Runner_routing.Vertex_mistral);
  assert_eq "vertex mistral name" "google-vertex/mistral"
    (Runner_routing.route_to_string Runner_routing.Vertex_mistral);
  (match
     Provider_bedrock.Vertex.mistral_base_url ~project:(Some "proj")
       ~location:"us-central1" ()
   with
   | Ok base ->
       assert_true "mistral publisher base"
         (contains base
            "us-central1-aiplatform.googleapis.com/v1/projects/proj/locations/us-central1/publishers/mistralai/models")
   | Error _ -> failwith "mistral base failed");
  assert_eq "mistral path" "/mistral-large:streamRawPredict"
    (Provider_bedrock.Vertex.mistral_path "mistral-large");
  (* mistral body omits prompt_cache_key, keeps model *)
  let request =
    {
      (Provider_mistral.default_request ~provider:"google-vertex"
         ~model:"mistral-large"
         [ Provider_mistral.User [ Provider_mistral.Text "hi" ] ])
      with
      Provider_mistral.affinity = Some "session-1";
    }
  in
  (match Provider_bedrock.Vertex.mistral_body request with
   | Ok body ->
       let text = Provider_openai.json_to_string body in
       assert_true "no prompt_cache_key"
         (not (contains text "prompt_cache_key"));
       assert_true "model kept" (contains text "mistral-large")
   | Error _ -> failwith "mistral body failed");
  (* ChatGPT zstd default *)
  let credentials = Credential.create_store () in
  ignore
    (Credential.create credentials ~integration_id:"openai"
       (Credential.OAuth
          {
            method_id = "chatgpt-browser";
            refresh = "r";
            access = "a";
            expires = 0;
            metadata = None;
          }));
  let config =
    Runner_provider.create ~catalog:[] ~credentials
      ~getenv:(fun _ -> None) ()
  in
  assert_true "chatgpt zstd default"
    (Runner_provider.encoding_of config None ~provider_id:"openai"
       ~base_url:"https://chatgpt.com/backend-api/codex"
     = Some Ai_core.Request_encoding.Zstd);
  assert_true "custom baseURL no zstd"
    (Runner_provider.encoding_of config
       (Some
          (Json.Object
             [ ("baseURL", Json.String "https://example.com/v1") ]))
       ~provider_id:"openai" ~base_url:"https://example.com/v1"
     = None);
  assert_true "explicit encoding beats zstd"
    (Runner_provider.encoding_of config
       (Some (Json.Object [ ("encoding", Json.String "gzip") ]))
       ~provider_id:"openai"
       ~base_url:"https://chatgpt.com/backend-api/codex"
     = Some Ai_core.Request_encoding.Gzip);
  print_endline "test_provider3 ok"

(* gap15: projection/hosted/effort wiring *)
let () =
  let check name condition =
    if not condition then failwith ("provider3-wire: " ^ name)
  in
  let tool name schema : Provider_openai.tool =
    { name; description = name; input_schema = schema; async_ = None; native = None; freeform = None }
  in
  let obj fields = Message.Object fields in
  let str s = Message.String s in
  let tools =
    Provider3_wire.dedupe_tools
      [
        tool "a" (obj [ ("type", str "object") ]);
        tool "b" (obj [ ("type", str "object") ]);
        tool "a" (obj [ ("type", str "object"); ("x", Message.Int 1) ]);
      ]
  in
  check "dedupe" (List.length tools = 2 && (List.hd tools).name = "a");
  check "dedupe last"
    (Provider_openai.field "x" (List.hd tools).Provider_openai.input_schema
    = Some (Message.Int 1));
  let projected =
    Provider3_wire.project_tools ~model_id:"gpt-x"
      [ tool "t" (obj [ ("properties", obj []) ]) ]
  in
  check "object root"
    (Provider_openai.field "type" (List.hd projected).Provider_openai.input_schema
    = Some (str "object"));
  let enum_tool =
    tool "t"
      (obj
         [
           ("type", str "object");
           ( "properties",
             obj [ ("e", obj [ ("enum", Message.Array [ str "a" ]) ]) ] );
         ])
  in
  let enum_type tools =
    match Provider_openai.field "properties" (List.hd tools).Provider_openai.input_schema with
    | Some props -> (
        match Provider_openai.field "e" props with
        | Some e -> Provider_openai.field "type" e
        | None -> None)
    | None -> None
  in
  check "kimi moonshot"
    (enum_type (Provider3_wire.project_tools ~model_id:"kimi-k2" [ enum_tool ])
    = Some (str "string"));
  check "sanitizer none"
    (enum_type
       (Provider3_wire.project_tools ~sanitizer:"none" ~model_id:"kimi-k2"
          [ enum_tool ])
    = None);
  let hosted =
    Provider3_wire.hosted_declarations
      (Some
         (Json.Object
            [
              ( "tools",
                Json.Array
                  [
                    Json.Object [ ("type", Json.String "function") ];
                    Json.Object
                      [
                        ("type", Json.String "web_search_20250305");
                        ("name", Json.String "web_search");
                      ];
                  ] );
            ]))
      None
  in
  check "hosted count" (List.length hosted = 1);
  let body =
    Provider3_wire.append_hosted Provider3_wire.Tools_array
      (obj [ ("tools", Message.Array [ obj [ ("name", str "read") ] ]) ])
      hosted
  in
  check "hosted appended"
    (match Provider_openai.field "tools" body with
     | Some (Message.Array items) -> List.length items = 2
     | _ -> false);
  let bedrock_body =
    Provider3_wire.append_hosted Provider3_wire.Bedrock_tool_config
      (obj
         [
           ( "toolConfig",
             obj [ ("tools", Message.Array [ obj [ ("toolSpec", obj []) ] ]) ]
           );
         ])
      hosted
  in
  check "bedrock hosted"
    (match Provider_openai.field "toolConfig" bedrock_body with
     | Some config -> (
         match Provider_openai.field "tools" config with
         | Some (Message.Array items) -> List.length items = 2
         | _ -> false)
     | None -> false);
  let model : Message.model_ref =
    {
      id = "claude-opus-5-0";
      providerID = "amazon-bedrock";
      variant = Some "high";
    }
  in
  let history_for model =
    [
      Message.ModelSelected
        {
          base = Message.base ();
          model;
          previous = Some { model with variant = Some "low" };
        };
    ]
  in
  let keep, frozen =
    Provider3_wire.effort_plan ~protocol:Effort_updates.Mantle_messages
      ~model_id:model.id ~current:(Some "high") (history_for model) model
  in
  check "mantle opus5.0 strips" (not keep && frozen = Some "high");
  let model51 = { model with id = "claude-opus-5-1" } in
  let keep, frozen =
    Provider3_wire.effort_plan ~protocol:Effort_updates.Mantle_messages
      ~model_id:model51.id ~current:(Some "high") (history_for model51)
      model51
  in
  check "mantle opus5.1 keeps" (keep && frozen = Some "low");
  let lowered =
    Provider_anthropic.lower_message
      (Provider_anthropic.Effort_update (Some "high"))
  in
  check "marker shape"
    (Provider_openai.field "role" lowered = Some (str "system")
    &&
    match Provider_openai.field "output_config" lowered with
    | Some config -> Provider_openai.field "effort" config = Some (str "high")
    | None -> false);
  print_endline "test_provider3 wire ok"
