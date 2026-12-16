open Ocaml_opencode_lib

(* Ported from opencode packages/ai/test/provider/cohere.test.ts
   (13 cases, incl. the 8-row HTTP error table) plus the recorded
   scenario shapes from cohere.recorded.test.ts replayed inline. *)

let field = Provider_openai.field
let string_field = Provider_openai.string_field

let messages body =
  match field "messages" body with
  | Some (Message.Array items) -> items
  | _ -> assert false

let body_of request =
  match Provider_cohere.body request with
  | Ok body -> body
  | Error e -> failwith e.Provider_openai.message

let sse payloads =
  String.concat ""
    (List.map (fun payload -> "data: " ^ payload ^ "\n\n") payloads)

let events_of payloads =
  match Provider_cohere.parse_sse (sse payloads) with
  | Ok events -> events
  | Error e -> failwith e.Provider_openai.message

let text_of events =
  String.concat ""
    (List.filter_map
       (function Turn.Text_delta { text; _ } -> Some text | _ -> None)
       events)

let reasoning_of events =
  String.concat ""
    (List.filter_map
       (function Turn.Reasoning_delta { text; _ } -> Some text | _ -> None)
       events)

let finish_of events =
  List.find_map
    (function
      | Turn.Finish { finish; usage; native } -> Some (finish, usage, native)
      | _ -> None)
    events

let () =
  (* exposes native and compatible endpoints without Core remapping *)
  assert (Provider_cohere.adapter = "cohere-chat");
  assert (Provider_cohere.provider_id = "cohere");
  assert (Provider_cohere.default_base_url = "https://api.cohere.com/v2");
  assert (
    Provider_cohere.compatibility_base_url
    = "https://api.cohere.ai/compatibility/v1");
  assert (Provider_cohere.path = "/chat");
  assert (Provider_cohere.auth_env = "COHERE_API_KEY");
  (* lowers native history, thinking, tools, and sampling *)
  let request =
    {
      (Provider_cohere.default_request ~provider:"cohere"
         ~model:"command-a-reasoning-08-2025"
         [
           Provider_cohere.User [ Provider_cohere.Text "Lookup Paris" ];
           Provider_cohere.Assistant
             [
               Provider_cohere.Tool_call
                 {
                   id = "lookup-1";
                   name = "lookup";
                   input =
                     Message.Object [ ("city", Message.String "Paris") ];
                 };
             ];
           Provider_cohere.Tool_result
             {
               id = "lookup-1";
               name = "lookup";
               result =
                 Provider_cohere.Json_result
                   (Message.Object [ ("sunny", Message.Bool true) ]);
             };
         ])
      with
      Provider_cohere.system =
        [ "Be concise.\nKeep this newline."; "Second instructions." ];
      tools =
        [
          Provider_cohere.tool ~name:"lookup"
            ~description:"Look up a city"
            (Message.Object
               [
                 ("type", Message.String "object");
                 ("properties", Message.Object []);
               ]);
        ];
      tool_choice = Some Provider_cohere.Required;
      thinking =
        Some { Provider_cohere.thinking_type = None; token_budget = Some 128 };
      max_tokens = Some 2048;
      top_p = Some 0.9;
      top_k = Some 10;
    }
  in
  let body = body_of request in
  assert (string_field "model" body = Some "command-a-reasoning-08-2025");
  assert (field "stream" body = Some (Message.Bool true));
  assert (field "p" body = Some (Message.Float 0.9));
  assert (field "k" body = Some (Message.Int 10));
  assert (field "max_tokens" body = Some (Message.Int 2048));
  assert (string_field "tool_choice" body = Some "REQUIRED");
  (match field "thinking" body with
   | Some thinking ->
       assert (string_field "type" thinking = Some "enabled");
       assert (field "token_budget" thinking = Some (Message.Int 128))
   | None -> assert false);
  (match messages body with
   | [ system; user; assistant; tool ] ->
       assert (string_field "role" system = Some "system");
       (match field "content" system with
        | Some (Message.Array [ first; second ]) ->
            assert (
              string_field "text" first
              = Some "Be concise.\nKeep this newline.");
            assert (string_field "text" second = Some "Second instructions.")
        | _ -> assert false);
       assert (string_field "role" user = Some "user");
       (match field "tool_calls" assistant with
        | Some (Message.Array [ call ]) ->
            assert (string_field "id" call = Some "lookup-1");
            (match field "function" call with
             | Some fn ->
                 assert (string_field "name" fn = Some "lookup");
                 assert (
                   string_field "arguments" fn = Some {|{"city":"Paris"}|})
             | None -> assert false)
        | _ -> assert false);
       assert (string_field "role" tool = Some "tool");
       assert (string_field "tool_call_id" tool = Some "lookup-1");
       assert (string_field "content" tool = Some {|{"sunny":true}|})
   | _ -> assert false);
  (* single system part lowers as a plain string; tool choice none /
     specific tool; unknown native keys pass through *)
  let body =
    body_of
      {
        (Provider_cohere.default_request ~provider:"cohere"
           ~model:"command-a-03-2025"
           [ Provider_cohere.User [ Provider_cohere.Text "Hi" ] ])
        with
        Provider_cohere.system = [ "Be brief." ];
        tools =
          [
            Provider_cohere.tool ~name:"a" ~description:"A"
              (Message.Object []);
            Provider_cohere.tool ~name:"b" ~description:"B"
              (Message.Object []);
          ];
        tool_choice = Some (Provider_cohere.Function "b");
        native = [ ("custom_option", Message.Int 7) ];
      }
  in
  (match messages body with
   | system :: _ -> assert (string_field "content" system = Some "Be brief.")
   | [] -> assert false);
  assert (string_field "tool_choice" body = Some "REQUIRED");
  (match field "tools" body with
   | Some (Message.Array [ only ]) -> (
       match field "function" only with
       | Some fn -> assert (string_field "name" fn = Some "b")
       | None -> assert false)
   | _ -> assert false);
  assert (field "custom_option" body = Some (Message.Int 7));
  (* compatibility omits unsupported OpenAI fields *)
  let compat =
    Provider_cohere.compatibility_body
      {
        (Provider_openai.default_request ~provider:"cohere"
           ~model:"command-a-reasoning-08-2025"
           [ Provider_openai.User "Hello" ])
        with
        Provider_openai.reasoning_effort = Some "high";
        max_tokens = Some 64;
      }
  in
  assert (string_field "reasoning_effort" compat = Some "high");
  assert (field "max_tokens" compat = Some (Message.Int 64));
  assert (field "stream" compat = Some (Message.Bool true));
  (match field "stream_options" compat with
   | Some options ->
       assert (field "include_usage" options = Some (Message.Bool true))
   | None -> assert false);
  List.iter
    (fun key -> assert (field key compat = None))
    [ "store"; "max_completion_tokens"; "parallel_tool_calls"; "prompt_cache_key" ];
  (* maps inclusive usage while retaining distinct billed units *)
  let events =
    events_of
      [
        {|{"type":"message-start"}|};
        {|{"type":"content-start","index":0,"delta":{"message":{"content":{"type":"thinking","thinking":""}}}}|};
        {|{"type":"content-delta","index":0,"delta":{"message":{"content":{"thinking":"Think"}}}}|};
        {|{"type":"content-end","index":0}|};
        {|{"type":"content-start","index":1,"delta":{"message":{"content":{"type":"text","text":""}}}}|};
        {|{"type":"content-delta","index":1,"delta":{"message":{"content":{"text":"OK"}}}}|};
        {|{"type":"content-end","index":1}|};
        {|{"type":"message-end","delta":{"finish_reason":"COMPLETE","usage":{"tokens":{"input_tokens":100,"output_tokens":20,"reasoning_tokens":10},"billed_units":{"input_tokens":30,"output_tokens":15},"cached_tokens":60}}}|};
      ]
  in
  assert (text_of events = "OK");
  assert (reasoning_of events = "Think");
  (match finish_of events with
   | Some (finish, Some usage, Some native) ->
       assert (finish.Turn.reason = Turn.Stop);
       assert (finish.Turn.raw = Some "COMPLETE");
       assert (usage.Turn.inputTokens = Some 100.);
       assert (usage.Turn.nonCachedInputTokens = Some 40.);
       assert (usage.Turn.cacheReadInputTokens = Some 60.);
       assert (usage.Turn.outputTokens = Some 20.);
       assert (usage.Turn.reasoningTokens = Some 10.);
       assert (usage.Turn.totalTokens = Some 120.);
       (match List.assoc_opt "cohere" native with
        | Some cohere -> (
            match field "billed_units" cohere with
            | Some billed ->
                assert (field "input_tokens" billed = Some (Message.Int 30));
                assert (field "output_tokens" billed = Some (Message.Int 15))
            | None -> assert false)
        | None -> assert false)
   | _ -> assert false);
  assert (
    List.length
      (List.filter
         (function Turn.Finish _ -> true | _ -> false)
         events)
    = 1);
  (* rejects incomplete streams *)
  (match Provider_cohere.parse_sse (sse [ {|{"type":"message-start"}|} ]) with
   | Error e ->
       assert (e.Provider_openai.problem = "incomplete-stream");
       assert (
         Provider_openai.contains_ci e.Provider_openai.message
           "The provider response ended unexpectedly.");
       assert (Provider_cohere.retryable e.Provider_openai.problem)
   | Ok _ -> assert false);
  (* ignores unknown stream events but rejects malformed known ones *)
  let events =
    events_of
      [
        {|{"type":"message-start"}|};
        {|{"type":"debug","detail":"new event type"}|};
        {|{"type":"content-delta","index":0,"delta":{"message":{"content":{"text":"OK"}}}}|};
        {|{"type":"content-end","index":0}|};
        {|{"type":"message-end","delta":{"finish_reason":"COMPLETE"}}|};
      ]
  in
  assert (text_of events = "OK");
  (match
     Provider_cohere.parse_sse
       (sse
          [
            {|{"type":"message-start"}|};
            {|{"type":"content-delta","delta":{"message":{"content":{"text":"OK"}}}}|};
            {|{"type":"message-end","delta":{"finish_reason":"COMPLETE"}}|};
          ])
   with
   | Error e -> assert (e.Provider_openai.problem = "invalid-output")
   | Ok _ -> assert false);
  (* preserves native tool plans in continued history *)
  let events =
    events_of
      [
        {|{"type":"message-start"}|};
        {|{"type":"tool-plan-delta","delta":{"message":{"tool_plan":"Look up the weather."}}}|};
        {|{"type":"tool-call-start","index":0,"delta":{"message":{"tool_calls":{"id":"lookup-1","function":{"name":"lookup","arguments":""}}}}}|};
        {|{"type":"tool-call-delta","index":0,"delta":{"message":{"tool_calls":{"function":{"arguments":"{\"city\":\"Paris\"}"}}}}}|};
        {|{"type":"tool-call-end","index":0}|};
        {|{"type":"message-end","delta":{"finish_reason":"TOOL_CALL"}}|};
      ]
  in
  assert (reasoning_of events = "Look up the weather.");
  (match
     List.find_map
       (function
         | Turn.Tool_call { id; name; input; _ } -> Some (id, name, input)
         | _ -> None)
       events
   with
   | Some ("lookup-1", "lookup", input) ->
       assert (string_field "city" input = Some "Paris")
   | _ -> assert false);
  (match finish_of events with
   | Some (finish, _, _) -> assert (finish.Turn.reason = Turn.Tool_calls)
   | None -> assert false);
  let body =
    body_of
      (Provider_cohere.default_request ~provider:"cohere"
         ~model:"command-a-03-2025"
         [
           Provider_cohere.Assistant
             [
               Provider_cohere.Tool_plan "Look up the weather.";
               Provider_cohere.Tool_call
                 {
                   id = "lookup-1";
                   name = "lookup";
                   input =
                     Message.Object [ ("city", Message.String "Paris") ];
                 };
             ];
           Provider_cohere.Tool_result
             {
               id = "lookup-1";
               name = "lookup";
               result =
                 Provider_cohere.Json_result
                   (Message.Object [ ("sunny", Message.Bool true) ]);
             };
         ])
  in
  (match messages body with
   | [ assistant; tool ] ->
       assert (string_field "role" assistant = Some "assistant");
       assert (
         string_field "tool_plan" assistant = Some "Look up the weather.");
       (match field "tool_calls" assistant with
        | Some (Message.Array [ call ]) ->
            assert (string_field "id" call = Some "lookup-1")
        | _ -> assert false);
       assert (string_field "tool_call_id" tool = Some "lookup-1")
   | _ -> assert false);
  (* keeps images and text in their original tool results *)
  let url = "https://example.com/second.jpg" in
  let body =
    body_of
      (Provider_cohere.default_request ~provider:"cohere"
         ~model:"command-a-plus-05-2026"
         [
           Provider_cohere.Tool_result
             {
               id = "first";
               name = "read";
               result =
                 Provider_cohere.Content_result
                   [
                     Provider_cohere.Tool_text "Before";
                     Provider_cohere.Tool_file
                       { mime = "image/png"; uri = "data:image/png;base64,AQID" };
                     Provider_cohere.Tool_text "After";
                   ];
             };
           Provider_cohere.Tool_result
             {
               id = "second";
               name = "read";
               result =
                 Provider_cohere.Content_result
                   [ Provider_cohere.Tool_file { mime = "image/jpeg"; uri = url } ];
             };
         ])
  in
  (match messages body with
   | [ first; second ] ->
       (match field "content" first with
        | Some (Message.Array [ before; image; after ]) ->
            assert (string_field "text" before = Some "Before");
            assert (string_field "type" image = Some "image_url");
            (match field "image_url" image with
             | Some image_url ->
                 assert (
                   string_field "url" image_url
                   = Some "data:image/png;base64,AQID")
             | None -> assert false);
            assert (string_field "text" after = Some "After")
        | _ -> assert false);
       (match field "content" second with
        | Some (Message.Array [ image ]) -> (
            match field "image_url" image with
            | Some image_url -> assert (string_field "url" image_url = Some url)
            | None -> assert false)
        | _ -> assert false)
   | _ -> assert false);
  (* rejects unsupported media instead of silently dropping it *)
  (match
     Provider_cohere.body
       (Provider_cohere.default_request ~provider:"cohere"
          ~model:"command-a-03-2025"
          [
            Provider_cohere.User
              [
                Provider_cohere.Media
                  {
                    Provider_cohere.media_type = "audio/wav";
                    url = None;
                    data_url = Some "data:audio/wav;base64,Zm9v";
                  };
              ];
          ])
   with
   | Error e -> assert (e.Provider_openai.problem = "invalid-request")
   | Ok _ -> assert false);
  (match
     Provider_cohere.body
       (Provider_cohere.default_request ~provider:"cohere"
          ~model:"command-a-plus-05-2026"
          [
            Provider_cohere.Tool_result
              {
                id = "audio";
                name = "read";
                result =
                  Provider_cohere.Content_result
                    [
                      Provider_cohere.Tool_file
                        {
                          mime = "audio/wav";
                          uri = "data:audio/wav;base64,Zm9v";
                        };
                    ];
              };
          ])
   with
   | Error e ->
       assert (e.Provider_openai.problem = "invalid-request");
       assert (
         Provider_openai.contains_ci e.Provider_openai.message "audio/wav")
   | Ok _ -> assert false);
  (* thinking budgets must be positive integers *)
  (match
     Provider_cohere.body
       {
         (Provider_cohere.default_request ~provider:"cohere"
            ~model:"command-a-reasoning-08-2025"
            [ Provider_cohere.User [ Provider_cohere.Text "Hello" ] ])
         with
         Provider_cohere.thinking =
           Some
             { Provider_cohere.thinking_type = None; token_budget = Some 0 };
       }
   with
   | Error e -> assert (e.Provider_openai.problem = "invalid-request")
   | Ok _ -> assert false);
  (* fits thinking budgets under the output limit *)
  let body =
    body_of
      {
        (Provider_cohere.default_request ~provider:"cohere"
           ~model:"command-a-reasoning-08-2025"
           [ Provider_cohere.User [ Provider_cohere.Text "Hi" ] ])
        with
        Provider_cohere.thinking =
          Some
            {
              Provider_cohere.thinking_type = None;
              token_budget = Some 31999;
            };
        max_tokens = Some 4096;
      }
  in
  (match field "thinking" body with
   | Some thinking ->
       assert (string_field "type" thinking = Some "enabled");
       assert (field "token_budget" thinking = Some (Message.Int 2048))
   | None -> assert false);
  (* HTTP errors map to AI error reasons (8 documented rows) *)
  let errors =
    [
      (401, None, "Incorrect API key provided: ***-123.", "auth", false);
      (404, None, "model 'no-such-model-xyz' not found", "invalid-request", false);
      ( 400,
        None,
        "invalid request: temperature must be between 0 and 2.0 inclusive.",
        "invalid-request",
        false );
      ( 400,
        Some "TOO_MANY_TOKENS",
        "too many tokens: size limit exceeded by 168512 tokens. The limit \
         for this model is 132000 tokens.",
        "context-overflow",
        false );
      ( 400,
        Some "TOO_MANY_TOKENS",
        "too many tokens: max tokens must be less than or equal to 4096, \
         the maximum output length for this model - received 1000000.",
        "invalid-request",
        false );
      ( 402,
        None,
        "Please add or update your payment method to continue",
        "quota",
        false );
      ( 429,
        None,
        "You are using a Trial key, which is limited to 40 API calls / \
         minute.",
        "rate-limit",
        true );
      (500, None, "internal server error", "internal", true);
    ]
  in
  List.iter
    (fun (status, error_type, message, problem, retry) ->
      let body =
        Provider_openai.json_to_string
          (Message.Object
             ([ ("id", Message.String "fixture") ]
             @ (match error_type with
                | Some error_type ->
                    [ ("error_type", Message.String error_type) ]
                | None -> [])
             @ [ ("message", Message.String message) ]))
      in
      let error = Provider_cohere.error_of_http ~status body in
      assert (error.Provider_openai.message = message);
      assert (error.Provider_openai.problem = problem);
      assert (Provider_cohere.retryable error.Provider_openai.problem = retry))
    errors;
  (* fails a stream that ends with finish_reason ERROR or TIMEOUT *)
  List.iter
    (fun (finish_reason, problem) ->
      match
        Provider_cohere.parse_sse
          (sse
             [
               {|{"type":"message-start"}|};
               {|{"type":"content-delta","index":0,"delta":{"message":{"content":{"text":"Partial ans"}}}}|};
               Printf.sprintf
                 {|{"type":"message-end","delta":{"finish_reason":"%s"}}|}
                 finish_reason;
             ])
      with
      | Error e -> assert (e.Provider_openai.problem = problem)
      | Ok _ -> assert false)
    [ ("ERROR", "unknown"); ("TIMEOUT", "internal") ];
  (* recorded shapes: native text/usage, thinking budget, tool loop *)
  let events =
    events_of
      [
        {|{"type":"message-start"}|};
        {|{"type":"content-delta","index":0,"delta":{"message":{"content":{"text":"OK"}}}}|};
        {|{"type":"content-end","index":0}|};
        {|{"type":"message-end","delta":{"finish_reason":"COMPLETE","usage":{"tokens":{"input_tokens":12,"output_tokens":3},"billed_units":{"input_tokens":12,"output_tokens":3}}}}|};
      ]
  in
  assert (text_of events = "OK");
  (match finish_of events with
   | Some (finish, Some usage, _) ->
       assert (finish.Turn.reason = Turn.Stop);
       assert (finish.Turn.raw = Some "COMPLETE");
       assert (usage.Turn.inputTokens = Some 12.);
       assert (usage.Turn.outputTokens = Some 3.)
   | _ -> assert false);
  print_endline "test_provider_cohere ok"
