open Ocaml_opencode_lib

(* Ported from opencode packages/ai/test/provider/alibaba.test.ts
   (11 cases). Recorded/live cases are not ported. *)

let field = Provider_openai.field
let string_field = Provider_openai.string_field

let tool : Provider_openai.tool =
  {
    name = "lookup";
    description = "Look up a value";
    input_schema =
      Message.Object
        [
          ("type", Message.String "object");
          ( "properties",
            Message.Object
              [ ("key", Message.Object [ ("type", Message.String "string") ]) ]
          );
        ];
    async_ = None;
    native = None;
    freeform = None;
  }

let ok = function
  | Ok value -> value
  | Error (e : Provider_openai.error) -> failwith e.message

let placement ?region ?workspace_id ?base_url () =
  ok (Provider_alibaba.resolve_placement ?region ?workspace_id ?base_url ())

let () =
  (* Alibaba Chat takes input_audio data URLs *)
  let body =
    ok
      (Provider_alibaba.chat_body
         (Provider_alibaba.default_chat_request ~model:"qwen-omni-turbo"
            [
              Provider_alibaba.Chat_user_audio
                { media_type = "audio/wav"; data = "UklGRg==" };
            ]))
  in
  (match field "messages" body with
  | Some (Message.Array [ message ]) ->
      assert (
        field "content" message
        = Some
            (Message.Array
               [
                 Message.Object
                   [
                     ("type", Message.String "input_audio");
                     ( "input_audio",
                       Message.Object
                         [
                           ( "data",
                             Message.String "data:audio/wav;base64,UklGRg==" );
                           ("format", Message.String "wav");
                         ] );
                   ];
               ]))
  | _ -> assert false);

  (* Alibaba owns regional shared and workspace-specific endpoints *)
  let apis = [ "chat-completions"; "messages"; "responses" ] in
  let bases =
    [
      ("chat-completions", "/compatible-mode/v1");
      ("messages", "/apps/anthropic/v1");
      ("responses", "/compatible-mode/v1");
    ]
  in
  List.iter
    (fun region ->
      let p = placement ~region ~workspace_id:"llm-fixture" () in
      List.iter
        (fun api ->
          assert (
            Provider_alibaba.base_url_of p api
            = "https://llm-fixture." ^ region ^ ".maas.aliyuncs.com"
              ^ List.assoc api bases))
        apis;
      (* compiled bodies carry the model and none of the native
         controls by default *)
      let chat =
        ok
          (Provider_alibaba.chat_body
             (Provider_alibaba.default_chat_request ~model:"qwen-plus-us"
                [ Provider_alibaba.Chat_user "Hello" ]))
      in
      let messages =
        ok
          (Provider_alibaba.messages_body
             (Provider_alibaba.default_messages_request ~model:"qwen-plus-us"
                [ Provider_alibaba.Messages_user "Hello" ]))
      in
      let responses =
        ok
          (Provider_alibaba.responses_body
             (Provider_alibaba.default_responses_request ~model:"qwen-plus-us"
                [ Provider_openai.User "Hello" ]))
      in
      List.iter
        (fun body ->
          assert (string_field "model" body = Some "qwen-plus-us");
          List.iter
            (fun name -> assert (field name body = None))
            [
              "thinking";
              "enable_thinking";
              "thinking_budget";
              "preserve_thinking";
              "reasoning_effort";
              "reasoning";
              "output_config";
              "store";
              "tool_stream";
            ])
        [ chat; messages; responses ])
    [
      "ap-southeast-1";
      "cn-beijing";
      "cn-hongkong";
      "us-east-1";
      "eu-central-1";
      "ap-northeast-1";
    ];
  List.iter
    (fun (region, host) ->
      let p = placement ~region () in
      List.iter
        (fun api ->
          assert (
            Provider_alibaba.base_url_of p api
            = "https://" ^ host ^ List.assoc api bases))
        apis)
    [
      ("ap-southeast-1", "dashscope-intl.aliyuncs.com");
      ("cn-beijing", "dashscope.aliyuncs.com");
      ("cn-hongkong", "cn-hongkong.dashscope.aliyuncs.com");
      ("us-east-1", "dashscope-us.aliyuncs.com");
    ];

  (* Alibaba requires explicit placement and supports complete base
     URL overrides *)
  List.iter
    (fun region ->
      match Provider_alibaba.resolve_placement ~region () with
      | Error (e : Provider_openai.error) ->
          assert (
            e.message
            = "Alibaba region " ^ region
              ^ " requires workspaceID or baseURL")
      | Ok _ -> assert false)
    [ "eu-central-1"; "ap-northeast-1"; "future-region" ];
  List.iter
    (fun p ->
      List.iter
        (fun api ->
          assert (
            Provider_alibaba.base_url_of p api
            = "https://gateway.example/prefix"))
        apis)
    [
      placement ~base_url:"https://gateway.example/prefix" ();
      placement ~region:"future-region" ~workspace_id:"ignored"
        ~base_url:"https://gateway.example/prefix" ();
    ];
  assert (
    (placement ~region:"future-region" ~workspace_id:"llm-fixture" ())
      .chat_base_url
    = "https://llm-fixture.future-region.maas.aliyuncs.com/compatible-mode/v1");

  (* Alibaba resolves explicit auth, API keys, and regional
     environment credentials *)
  let getenv_of pairs name = List.assoc_opt name pairs in
  assert (
    Provider_alibaba.auth_headers
      ~getenv:
        (getenv_of
           [ ("DASHSCOPE_API_KEY", "primary"); ("ALIBABA_API_KEY", "fallback") ])
      ()
    = [ ("authorization", "Bearer primary") ]);
  assert (
    Provider_alibaba.auth_headers
      ~getenv:(getenv_of [ ("ALIBABA_API_KEY", "fallback") ]) ()
    = [ ("authorization", "Bearer fallback") ]);
  assert (
    Provider_alibaba.auth_headers ~api_key:"explicit"
      ~getenv:(getenv_of [ ("DASHSCOPE_API_KEY", "primary") ]) ()
    = [ ("authorization", "Bearer explicit") ]);
  assert (
    Provider_alibaba.auth_headers
      ~custom_header:("x-custom-key", "custom")
      ~getenv:(getenv_of [ ("DASHSCOPE_API_KEY", "primary") ]) ()
    = [ ("x-custom-key", "custom") ]);

  (* Alibaba keeps native reasoning controls and future efforts on
     their selected API *)
  List.iter
    (fun effort ->
      let chat =
        ok
          (Provider_alibaba.chat_body
             {
               (Provider_alibaba.default_chat_request ~model:"qwen3.8-max"
                  [ Provider_alibaba.Chat_user "Hello" ])
               with
               native =
                 Message.Object [ ("reasoningEffort", Message.String effort) ];
             })
      in
      let messages =
        ok
          (Provider_alibaba.messages_body
             {
               (Provider_alibaba.default_messages_request ~model:"qwen3.8-max"
                  [ Provider_alibaba.Messages_user "Hello" ])
               with
               native = Message.Object [ ("effort", Message.String effort) ];
             })
      in
      let responses =
        ok
          (Provider_alibaba.responses_body
             {
               (Provider_alibaba.default_responses_request ~model:"qwen3.8-max"
                  [ Provider_openai.User "Hello" ])
               with
               native =
                 Message.Object [ ("reasoningEffort", Message.String effort) ];
             })
      in
      assert (string_field "reasoning_effort" chat = Some effort);
      assert (
        field "output_config" messages
        = Some (Message.Object [ ("effort", Message.String effort) ]));
      assert (
        field "reasoning" responses
        = Some (Message.Object [ ("effort", Message.String effort) ]));
      List.iter
        (fun body ->
          assert (field "thinking" body = None);
          assert (field "enable_thinking" body = None))
        [ chat; messages; responses ])
    [ "none"; "minimal"; "low"; "medium"; "high"; "xhigh"; "max"; "future-effort" ];
  List.iter
    (fun enable_thinking ->
      let chat =
        ok
          (Provider_alibaba.chat_body
             {
               (Provider_alibaba.default_chat_request ~model:"qwen3.7-plus"
                  [ Provider_alibaba.Chat_user "Hello" ])
               with
               tools = [ tool ];
               max_tokens = Some 1234;
               top_k = Some 20;
               native =
                 Message.Object
                   [
                     ("enableThinking", Message.Bool enable_thinking);
                     ("thinkingBudget", Message.Int 512);
                     ("preserveThinking", Message.Bool false);
                     ("clearThinking", Message.Bool false);
                     ("toolStream", Message.Bool false);
                     ("parallelToolCalls", Message.Bool false);
                     ("repetitionPenalty", Message.Float 1.1);
                     ( "responseFormat",
                       Message.Object [ ("type", Message.String "json_object") ]
                     );
                     ("enableSearch", Message.Bool true);
                     ( "searchOptions",
                       Message.Object
                         [
                           ("forced_search", Message.Bool true);
                           ("search_strategy", Message.String "future-strategy");
                           ("enable_search_extension", Message.Bool false);
                         ] );
                   ];
             })
      in
      assert (field "enable_thinking" chat = Some (Message.Bool enable_thinking));
      assert (field "thinking_budget" chat = Some (Message.Int 512));
      assert (field "preserve_thinking" chat = Some (Message.Bool false));
      assert (field "clear_thinking" chat = Some (Message.Bool false));
      assert (field "tool_stream" chat = Some (Message.Bool false));
      assert (field "parallel_tool_calls" chat = Some (Message.Bool false));
      assert (field "repetition_penalty" chat = Some (Message.Float 1.1));
      assert (field "max_completion_tokens" chat = Some (Message.Int 1234));
      assert (field "max_tokens" chat = None);
      assert (field "top_k" chat = Some (Message.Int 20));
      assert (
        field "response_format" chat
        = Some (Message.Object [ ("type", Message.String "json_object") ]));
      assert (field "enable_search" chat = Some (Message.Bool true));
      assert (
        field "search_options" chat
        = Some
            (Message.Object
               [
                 ("forced_search", Message.Bool true);
                 ("search_strategy", Message.String "future-strategy");
                 ("enable_search_extension", Message.Bool false);
               ]));
      (* tools carry no strict flag *)
      (match field "tools" chat with
      | Some (Message.Array [ tool_json ]) -> (
          match field "function" tool_json with
          | Some function_ -> assert (field "strict" function_ = None)
          | None -> assert false)
      | _ -> assert false);
      let responses =
        ok
          (Provider_alibaba.responses_body
             {
               (Provider_alibaba.default_responses_request ~model:"qwen3.7-plus"
                  [ Provider_openai.User "Hello" ])
               with
               native =
                 Message.Object
                   [
                     ("enableThinking", Message.Bool enable_thinking);
                     ("store", Message.Bool false);
                     ("previousResponseId", Message.String "resp_previous");
                   ];
             })
      in
      assert (
        field "enable_thinking" responses
        = Some (Message.Bool enable_thinking));
      assert (field "store" responses = Some (Message.Bool false));
      assert (
        string_field "previous_response_id" responses = Some "resp_previous"))
    [ true; false ];
  List.iter
    (fun (thinking, expected) ->
      let messages =
        ok
          (Provider_alibaba.messages_body
             {
               (Provider_alibaba.default_messages_request ~model:"qwen3.7-plus"
                  [ Provider_alibaba.Messages_user "Hello" ])
               with
               native = Message.Object [ ("thinking", thinking) ];
             })
      in
      assert (field "thinking" messages = Some expected))
    [
      ( Message.Object [ ("type", Message.String "enabled") ],
        Message.Object [ ("type", Message.String "enabled") ] );
      ( Message.Object [ ("type", Message.String "disabled") ],
        Message.Object [ ("type", Message.String "disabled") ] );
      ( Message.Object
          [ ("type", Message.String "enabled"); ("budgetTokens", Message.Int 512) ],
        Message.Object
          [ ("type", Message.String "enabled"); ("budget_tokens", Message.Int 512) ]
      );
      ( Message.Object
          [ ("type", Message.String "future"); ("budget_tokens", Message.Int 4096) ],
        Message.Object
          [ ("type", Message.String "future"); ("budget_tokens", Message.Int 4096) ]
      );
    ];

  (* Alibaba fits explicit thinking budgets to half the output limit *)
  let chat_budget max_tokens =
    let body =
      ok
        (Provider_alibaba.chat_body
           {
             (Provider_alibaba.default_chat_request ~model:"qwen3.7-plus"
                [ Provider_alibaba.Chat_user "hi" ])
             with
             max_tokens;
             native =
               Message.Object
                 [
                   ("enableThinking", Message.Bool true);
                   ("thinkingBudget", Message.Int 131_071);
                 ];
           })
    in
    field "thinking_budget" body
  in
  assert (chat_budget (Some 32_000) = Some (Message.Int 16_000));
  assert (chat_budget None = Some (Message.Int 131_071));
  let messages =
    ok
      (Provider_alibaba.messages_body
         {
           (Provider_alibaba.default_messages_request ~model:"qwen3.7-plus"
              [ Provider_alibaba.Messages_user "hi" ])
           with
           max_tokens = Some 32_000;
           native =
             Message.Object
               [
                 ( "thinking",
                   Message.Object
                     [
                       ("type", Message.String "enabled");
                       ("budgetTokens", Message.Int 131_071);
                     ] );
               ];
         })
  in
  assert (
    field "thinking" messages
    = Some
        (Message.Object
           [
             ("type", Message.String "enabled");
             ("budget_tokens", Message.Int 16_000);
           ]));

  (* Alibaba validates malformed options before execution *)
  let invalid result =
    match result with
    | Error (e : Provider_openai.error) -> assert (e.problem = "invalid-request")
    | Ok _ -> assert false
  in
  invalid
    (Provider_alibaba.chat_body
       {
         (Provider_alibaba.default_chat_request ~model:"qwen3.8-max"
            [ Provider_alibaba.Chat_user "Hello" ])
         with
         native =
           Message.Object [ ("preserveThinking", Message.String "false") ];
       });
  invalid
    (Provider_alibaba.messages_body
       {
         (Provider_alibaba.default_messages_request ~model:"qwen3.8-max"
            [ Provider_alibaba.Messages_user "Hello" ])
         with
         native =
           Message.Object
             [
               ( "thinking",
                 Message.Object
                   [
                     ("type", Message.String "enabled");
                     ("budgetTokens", Message.String "512");
                   ] );
             ];
       });
  invalid
    (Provider_alibaba.responses_body
       {
         (Provider_alibaba.default_responses_request ~model:"qwen3.8-max"
            [ Provider_openai.User "Hello" ])
         with
         native =
           Message.Object [ ("enableThinking", Message.String "false") ];
       });

  (* Alibaba preserves unsigned and signed Messages thinking without
     a budget requirement *)
  let result =
    ok
      (Provider_alibaba.messages_body
         {
           (Provider_alibaba.default_messages_request ~model:"qwen3.8-max" [])
           with
           native =
             Message.Object
               [
                 ( "thinking",
                   Message.Object [ ("type", Message.String "enabled") ] );
                 ("effort", Message.String "low");
               ];
           messages =
             [
               Provider_alibaba.Messages_user "Hello";
               Provider_alibaba.Messages_assistant
                 {
                   text = "";
                   reasoning =
                     [
                       { Provider_alibaba.text = "unsigned"; signature = None };
                       {
                         Provider_alibaba.text = "signed";
                         signature = Some "opaque";
                       };
                     ];
                   tool_calls = [];
                 };
             ];
         })
  in
  assert (
    field "thinking" result
    = Some (Message.Object [ ("type", Message.String "enabled") ]));
  (match field "messages" result with
  | Some (Message.Array [ _; assistant ]) ->
      assert (
        field "content" assistant
        = Some
            (Message.Array
               [
                 Message.Object
                   [
                     ("type", Message.String "thinking");
                     ("thinking", Message.String "unsigned");
                     ("signature", Message.String "");
                   ];
                 Message.Object
                   [
                     ("type", Message.String "thinking");
                     ("thinking", Message.String "signed");
                     ("signature", Message.String "opaque");
                   ];
               ]))
  | _ -> assert false);

  (* Alibaba serializes Messages configuration, per-request
     controls, and final HTTP overlays (body + headers portion) *)
  let p = placement ~base_url:"https://gateway.example/v1" () in
  assert (p.messages_base_url ^ Provider_alibaba.messages_path
          = "https://gateway.example/v1/messages");
  assert (
    Provider_alibaba.messages_headers ~api_key:"fixture"
      ~getenv:(fun _ -> None) ()
    = [
        ("authorization", "Bearer fixture");
        ("anthropic-version", "2023-06-01");
      ]);
  let body =
    ok
      (Provider_alibaba.messages_body
         {
           (Provider_alibaba.default_messages_request ~model:"qwen3.8-max"
              [ Provider_alibaba.Messages_user "Hello" ])
           with
           native =
             Message.Object
               [
                 ( "thinking",
                   Message.Object
                     [
                       ("type", Message.String "enabled");
                       ("budgetTokens", Message.Int 512);
                     ] );
                 ("effort", Message.String "low");
               ];
         })
  in
  assert (
    field "thinking" body
    = Some
        (Message.Object
           [
             ("type", Message.String "enabled");
             ("budget_tokens", Message.Int 512);
           ]));
  assert (
    field "output_config" body
    = Some (Message.Object [ ("effort", Message.String "low") ]));

  (* Alibaba Responses lowers hosted tools and named selection *)
  let request =
    {
      (Provider_alibaba.default_responses_request ~model:"qwen3.8-max"
         [ Provider_openai.User "Hello" ])
      with
      hosted_tools =
        [
          Provider_alibaba.Web_search;
          Provider_alibaba.Web_extractor;
          Provider_alibaba.Code_interpreter;
        ];
      base =
        {
          (Provider_responses.default_request ~provider:"alibaba"
             ~model:"qwen3.8-max" [ Provider_openai.User "Hello" ])
          with
          tools = [ tool ];
        };
    }
  in
  let compiled = ok (Provider_alibaba.responses_body request) in
  (match field "tools" compiled with
  | Some (Message.Array tools) ->
      assert (
        List.map (fun t -> string_field "type" t) tools
        = [
            Some "web_search";
            Some "web_extractor";
            Some "code_interpreter";
            Some "function";
          ]);
      assert (string_field "name" (List.nth tools 3) = Some "lookup")
  | _ -> assert false);
  let named =
    ok
      (Provider_alibaba.responses_body
         {
           request with
           hosted_tools = [];
           base = { request.base with tool_choice = Some (Function "lookup") };
         })
  in
  assert (
    field "tool_choice" named
    = Some
        (Message.Object
           [
             ("type", Message.String "allowed_tools");
             ("mode", Message.String "required");
             ( "tools",
               Message.Array
                 [
                   Message.Object
                     [
                       ("type", Message.String "function");
                       ("name", Message.String "lookup");
                     ];
                 ] );
           ]));
  (* hosted web_extractor_call stream item -> provider-executed call *)
  let events =
    ok
      (Provider_alibaba.parse_responses_sse
         "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"web_extractor_call\",\"id\":\"extract_1\",\"status\":\"completed\",\"urls\":[\"https://example.com\"],\"goal\":\"Read the page\",\"result\":{\"text\":\"fixture\"}}}\n\n\
          data: {\"type\":\"response.completed\",\"response\":{}}\n\n")
  in
  assert (
    List.exists
      (function
        | Turn.Tool_call { name = "web_extractor"; providerExecuted = Some true; input; _ } ->
            field "urls" input
            = Some (Message.Array [ Message.String "https://example.com" ])
            && string_field "goal" input = Some "Read the page"
        | _ -> false)
      events);
  (* replay restores the hosted item verbatim into input *)
  let item =
    Message.Object
      [
        ("type", Message.String "web_extractor_call");
        ("id", Message.String "extract_1");
        ( "urls",
          Message.Array [ Message.String "https://example.com" ] );
        ("goal", Message.String "Read the page");
        ("result", Message.Object [ ("text", Message.String "fixture") ]);
      ]
  in
  let replay =
    ok
      (Provider_alibaba.responses_body
         { request with hosted_tools = []; hosted_items = [ item ] })
  in
  (match field "input" replay with
  | Some (Message.Array input) -> assert (List.mem item input)
  | _ -> assert false);

  (* Alibaba Chat stops at [DONE] and Alibaba Messages ignores
     unknown SSE event names *)
  let chat_body =
    String.concat "\n\n"
      [
        "data: {\"choices\":[{\"delta\":{\"content\":\"Hi\"},\"finish_reason\":null}]}";
        "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
        "data: [DONE]";
        "data: not-valid-json";
        "";
      ]
  in
  let events = ok (Provider_alibaba.parse_chat_sse chat_body) in
  assert (Turn.text (Turn.fold events) = "Hi");
  let messages_body =
    String.concat "\n\n"
      [
        "event: keepalive\ndata: not-valid-json";
        "event: message_start\ndata: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":1,\"output_tokens\":0}}}";
        "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}";
        "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"Hello\"}}";
        "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":0}";
        "event: message_delta\ndata: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":1}}";
        "event: message_stop\ndata: {\"type\":\"message_stop\"}";
        "";
      ]
  in
  let events = ok (Provider_alibaba.parse_messages_sse messages_body) in
  assert (Turn.text (Turn.fold events) = "Hello");

  print_endline "test_provider_alibaba ok"
