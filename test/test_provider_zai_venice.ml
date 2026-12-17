open Ocaml_opencode_lib

module Z = Provider_zai_venice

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

let chat_request model =
  {
    (Provider_openai.default_request ~provider:"zai" ~model
       [ Provider_openai.User "Hello" ])
    with
    max_tokens = Some 123;
    tools = [ tool ];
  }

let sse payloads =
  String.concat ""
    (List.map (fun p -> "data: " ^ p ^ "\n\n") payloads)
  ^ "data: [DONE]\n\n"

let reasoning_text events =
  List.filter_map
    (function Turn.Reasoning_delta r -> Some r.text | _ -> None)
    events
  |> String.concat ""

let text_text events =
  List.filter_map
    (function Turn.Text_delta t -> Some t.text | _ -> None)
    events
  |> String.concat ""

let native_venice = function
  | Some fields -> List.assoc_opt "venice" fields
  | None -> None

let () =
  (* ZAI endpoints / auth / identity *)
  assert (Z.zai_base_url ^ Z.zai_chat_path
          = "https://api.z.ai/api/paas/v4/chat/completions");
  assert (Z.zai_coding_base_url ^ Z.zai_chat_path
          = "https://api.z.ai/api/coding/paas/v4/chat/completions");
  assert (Z.zai_messages_base_url ^ Z.zai_messages_path
          = "https://api.z.ai/api/anthropic/v1/messages");
  assert (Z.zai_responses_base_url ^ Z.zai_responses_path
          = "https://api.z.ai/api/v1/responses");
  assert (Z.zai_metadata_key = "zai");
  assert (Z.bearer_headers "fixture" = [ ("authorization", "Bearer fixture") ]);
  (* tool streaming model scope (ported table) *)
  List.iter
    (fun (model, supported) ->
      let body =
        Z.zai_chat_body
          ~options:
            {
              Z.empty_zai_chat_options with
              thinking =
                Some { Z.type_ = Some "enabled"; clear_thinking = Some false };
            }
          (chat_request model)
          [ Z.Chat_message (Provider_openai.User "Hello") ]
      in
      assert (string_field "model" body = Some model);
      assert (field "max_tokens" body = Some (Message.Int 123));
      assert (field "max_completion_tokens" body = None);
      assert (field "store" body = None);
      assert (
        field "tool_stream" body
        = if supported then Some (Message.Bool true) else None);
      (match field "thinking" body with
       | Some t ->
           assert (string_field "type" t = Some "enabled");
           assert (field "clear_thinking" t = Some (Message.Bool false))
       | None -> assert false);
      match field "tools" body with
      | Some (Message.Array [ t ]) -> (
          match field "function" t with
          | Some f -> assert (field "strict" f = None)
          | None -> assert false)
      | _ -> assert false)
    [
      ("glm-3.9", false);
      ("glm-4", false);
      ("glm-4.5", false);
      ("glm-4.5-air", false);
      ("glm-4.5-x", false);
      ("glm-4.6", true);
      ("glm-4.7-flash", true);
      ("glm-4.8", true);
      ("glm-4.10", true);
      ("glm-5", true);
      ("glm-5.3", true);
      ("glm-5.3-flash", true);
      ("glm-6", true);
      ("glm-10.1-new-family", true);
      ("zai/glm-6.1", true);
      ("GLM-4.6", true);
      ("not-glm-6", false);
      ("glm-4.60foo", false);
      ("glm-6.x", false);
      ("future-model", false);
    ];
  (* thinking variants + native fields *)
  List.iter
    (fun thinking ->
      let body =
        Z.zai_chat_body
          ~options:
            {
              Z.empty_zai_chat_options with
              thinking;
              tool_stream = Some false;
              do_sample = Some false;
              response_format = Some "json_object";
              request_id = Some "request-1";
              user_id = Some "user-1";
            }
          (chat_request "glm-5.2")
          [ Z.Chat_message (Provider_openai.User "Hello") ]
      in
      assert (field "tool_stream" body = Some (Message.Bool false));
      assert (field "do_sample" body = Some (Message.Bool false));
      assert (string_field "request_id" body = Some "request-1");
      assert (string_field "user_id" body = Some "user-1");
      match (thinking, field "thinking" body) with
      | None, None -> ()
      | Some _, Some _ -> ()
      | _ -> assert false)
    [
      None;
      Some { Z.type_ = Some "disabled"; clear_thinking = None };
      Some { Z.type_ = None; clear_thinking = Some false };
      Some { Z.type_ = Some "enabled"; clear_thinking = Some true };
    ];
  (* tool streaming requires tools, explicit overrides win *)
  List.iter
    (fun (model, tools, tool_stream, expected) ->
      let request = { (chat_request model) with tools } in
      let body =
        Z.zai_chat_body
          ~options:{ Z.empty_zai_chat_options with tool_stream }
          request
          [ Z.Chat_message (Provider_openai.User "Hello") ]
      in
      assert (
        field "tool_stream" body
        = Option.map (fun b -> Message.Bool b) expected))
    [
      ("glm-6.1", [], None, None);
      ("glm-4.5", [ tool ], Some true, Some true);
      ("glm-6.1", [ tool ], Some false, Some false);
      ("future-model", [ tool ], Some true, Some true);
    ];
  (* effort lowering per API, no invented thinking *)
  List.iter
    (fun effort ->
      let chat =
        Z.zai_chat_body
          ~options:
            { Z.empty_zai_chat_options with reasoning_effort = Some effort }
          (chat_request "glm-5.3")
          [ Z.Chat_message (Provider_openai.User "Hello") ]
      in
      assert (string_field "reasoning_effort" chat = Some effort);
      assert (field "thinking" chat = None);
      let messages =
        Z.zai_messages_body
          ~options:{ Z.empty_zai_messages_options with effort = Some effort }
          (Provider_anthropic.default_request ~model:"glm-5.3"
             [ Provider_anthropic.User "Hello" ])
      in
      (match field "output_config" messages with
       | Some oc -> assert (string_field "effort" oc = Some effort)
       | None -> assert false);
      assert (field "thinking" messages = None))
    [ "none"; "minimal"; "low"; "medium"; "high"; "xhigh"; "max"; "future-effort" ];
  List.iter
    (fun type_ ->
      let body =
        Z.zai_messages_body
          ~options:
            { Z.empty_zai_messages_options with thinking_type = Some type_ }
          (Provider_anthropic.default_request ~model:"glm-5.3"
             [ Provider_anthropic.User "Hello" ])
      in
      match field "thinking" body with
      | Some t ->
          assert (string_field "type" t = Some type_);
          assert (field "budget_tokens" t = None)
      | None -> assert false)
    [ "enabled"; "adaptive"; "disabled" ];
  (* PDF tool result as file part *)
  let body =
    Z.zai_chat_body (chat_request "glm-5.3-flash")
      [
        Z.Chat_message (Provider_openai.User "Read the report.");
        Z.Tool_file_result
          {
            id = "call_pdf";
            name = "read";
            filename = "report.pdf";
            mime = "application/pdf";
            uri = "data:application/pdf;base64,JVBERi0=";
          };
      ]
  in
  (match field "messages" body with
   | Some (Message.Array [ _; last ]) ->
       assert (string_field "role" last = Some "user");
       (match field "content" last with
        | Some (Message.Array [ part ]) ->
            assert (string_field "type" part = Some "file");
            (match field "file" part with
             | Some f ->
                 assert (string_field "filename" f = Some "report.pdf");
                 assert (
                   string_field "file_data" f
                   = Some "data:application/pdf;base64,JVBERi0=")
             | None -> assert false)
        | _ -> assert false)
   | _ -> assert false);
  (* invalid typed thinking rejected *)
  (match
     Z.decode_zai_chat_options
       (Some
          (Message.Object
             [
               ( "thinking",
                 Message.Object
                   [ ("clear_thinking", Message.String "false") ] );
             ]))
   with
   | Error e ->
       assert (e.problem = "invalid-request");
       assert (Provider_openai.contains_ci e.message "clear_thinking")
   | Ok _ -> assert false);
  (* unsigned + signed messages reasoning *)
  let body =
    Z.zai_messages_body
      (Provider_anthropic.default_request ~model:"glm-5.3"
         [
           Provider_anthropic.User "Hello";
           Provider_anthropic.Assistant
             {
               text = "";
               thinking = Some "unsigned";
               signature = None;
               tool_calls = [];
             };
           Provider_anthropic.Assistant
             {
               text = "";
               thinking = Some "signed";
               signature = Some "opaque";
               tool_calls = [];
             };
         ])
  in
  (match field "messages" body with
   | Some (Message.Array [ _; a1; a2 ]) ->
       let signature m =
         match field "content" m with
         | Some (Message.Array [ block ]) -> string_field "signature" block
         | _ -> None
       in
       assert (signature a1 = Some "");
       assert (signature a2 = Some "opaque")
   | _ -> assert false);
  (* configured/request merge order *)
  let merged =
    Z.merge_zai_chat_options
      {
        Z.empty_zai_chat_options with
        thinking =
          Some { Z.type_ = Some "enabled"; clear_thinking = Some true };
        reasoning_effort = Some "high";
      }
      {
        Z.empty_zai_chat_options with
        thinking = Some { Z.type_ = None; clear_thinking = Some false };
        reasoning_effort = Some "low";
      }
  in
  assert (merged.reasoning_effort = Some "low");
  (match merged.thinking with
   | Some t ->
       assert (t.type_ = Some "enabled");
       assert (t.clear_thinking = Some false)
   | None -> assert false);
  (* Venice identity / endpoint / defaults *)
  assert (Z.venice_api_name = "chat-completions");
  assert (Z.venice_url () = "https://api.venice.ai/api/v1/chat/completions");
  assert (
    Z.venice_url ~base_url:"https://gateway.example/v1"
      ~query:[ ("deployment", "private") ] ()
    = "https://gateway.example/v1/chat/completions?deployment=private");
  let venice_request =
    Provider_openai.default_request ~provider:"venice" ~model:"qwen3-6-27b"
      [ Provider_openai.User "Hello" ]
  in
  let body =
    Z.venice_body ~affinity:"session-123" venice_request
      [ Z.Chat_message (Provider_openai.User "Hello") ]
  in
  (match field "venice_parameters" body with
   | Some p ->
       assert (
         field "include_venice_system_prompt" p = Some (Message.Bool false))
   | None -> assert false);
  assert (string_field "prompt_cache_key" body = Some "session-123");
  assert (field "store" body = None);
  (match field "stream_options" body with
   | Some so -> assert (field "include_usage" so = Some (Message.Bool true))
   | None -> assert false);
  (* Venice typed options *)
  let body =
    Z.venice_body
      ~options:
        {
          Z.empty_venice_options with
          reasoning_effort = Some "future-effort";
          reasoning =
            Some
              {
                Z.effort = Some "high";
                enabled = Some true;
                summary = Some "concise";
              };
          parameters =
            {
              Z.empty_venice_parameters with
              include_venice_system_prompt = Some true;
              enable_web_search = Some "auto";
              strip_thinking_response = Some false;
            };
          parallel_tool_calls = Some false;
          max_completion_tokens = Some 123;
          min_p = Some 0.1;
          repetition_penalty = Some 1.1;
          stop_token_ids = Some [ 12 ];
          prompt_cache_retention = Some "24h";
          logprobs = Some true;
          top_logprobs = Some 2;
          min_temp = Some 0.1;
          max_temp = Some 1.5;
          response_format =
            Some (Message.Object [ ("type", Message.String "json_object") ]);
          user = Some "user-123";
        }
      ~top_k:20
      { venice_request with max_tokens = Some 200 }
      [ Z.Chat_message (Provider_openai.User "Hello") ]
  in
  assert (field "max_completion_tokens" body = Some (Message.Int 123));
  assert (field "max_tokens" body = None);
  assert (field "reasoning_effort" body = None);
  assert (field "top_k" body = Some (Message.Int 20));
  (match field "reasoning" body with
   | Some r ->
       assert (string_field "effort" r = Some "future-effort");
       assert (field "enabled" r = Some (Message.Bool true));
       assert (string_field "summary" r = Some "concise")
   | None -> assert false);
  (match field "venice_parameters" body with
   | Some p ->
       assert (string_field "enable_web_search" p = Some "auto");
       assert (
         field "include_venice_system_prompt" p = Some (Message.Bool true));
       assert (field "strip_thinking_response" p = Some (Message.Bool false))
   | None -> assert false);
  assert (string_field "user" body = Some "user-123");
  (* cache none + explicit promptCacheKey *)
  let body =
    Z.venice_body ~cache_none:true
      ~options:
        { Z.empty_venice_options with prompt_cache_key = Some "explicit-key" }
      venice_request
      [ Z.Chat_message (Provider_openai.User "Hello") ]
  in
  assert (field "prompt_cache_key" body = None);
  let body =
    Z.venice_body ~affinity:"session-123"
      ~options:
        { Z.empty_venice_options with prompt_cache_key = Some "explicit-key" }
      venice_request
      [ Z.Chat_message (Provider_openai.User "Hello") ]
  in
  assert (string_field "prompt_cache_key" body = Some "explicit-key");
  assert (field "promptCacheKey" body = None);
  (* disableParallelToolUse preserved, native override wins *)
  let body =
    Z.venice_body ~disable_parallel_tool_use:true
      { venice_request with tools = [ tool ] }
      [ Z.Chat_message (Provider_openai.User "Hello") ]
  in
  assert (field "parallel_tool_calls" body = Some (Message.Bool false));
  let body =
    Z.venice_body ~disable_parallel_tool_use:true
      ~options:
        { Z.empty_venice_options with parallel_tool_calls = Some true }
      { venice_request with tools = [ tool ] }
      [ Z.Chat_message (Provider_openai.User "Hello") ]
  in
  assert (field "parallel_tool_calls" body = Some (Message.Bool true));
  (* encrypted trailer hidden across every marker split, exact replay *)
  let marker = "__ENCRYPTED_REASONING__" in
  for split = 0 to String.length marker do
    let raw = "Visible summary\n" ^ marker ^ "id=rs_123\nopaque-payload" in
    let payloads =
      [
        Printf.sprintf
          {|{"choices":[{"delta":{"reasoning_content":%s},"finish_reason":null}]}|}
          (Provider_openai.json_to_string
             (Message.String
                ("Visible summary\n" ^ String.sub marker 0 split)));
        Printf.sprintf
          {|{"choices":[{"delta":{"reasoning_content":%s,"reasoning_details":[{"type":"reasoning.encrypted","data":"opaque-payload","format":"openai-responses-v1","id":"rs_123","index":0}]},"finish_reason":null}]}|}
          (Provider_openai.json_to_string
             (Message.String
                (String.sub marker split (String.length marker - split)
                 ^ "id=rs_123\nopaque-payload")));
        {|{"choices":[{"delta":{"content":"42"},"finish_reason":"stop"}]}|};
      ]
    in
    match Z.venice_parse_sse (sse payloads) with
    | Error e -> failwith e.message
    | Ok events ->
        assert (reasoning_text events = "Visible summary\n");
        assert (text_text events = "42");
        let encrypted =
          List.find_map
            (function
              | Turn.Reasoning_end { native; _ } -> (
                  match native_venice native with
                  | Some v -> string_field "encryptedReasoningContent" v
                  | None -> None)
              | _ -> None)
            events
        in
        assert (encrypted = Some raw)
  done;
  (* opaque-only + incomplete marker prefix *)
  List.iter
    (fun scalar ->
      let payload =
        Printf.sprintf
          {|{"choices":[{"delta":{"reasoning_content":%s},"finish_reason":null}]}|}
          (Provider_openai.json_to_string (Message.String scalar))
      in
      match
        Z.venice_parse_sse
          (sse
             [
               payload;
               {|{"choices":[{"delta":{"content":"42"},"finish_reason":"stop"}]}|};
             ])
      with
      | Error e -> failwith e.message
      | Ok events ->
          let expected =
            if Provider_openai.contains_ci scalar marker
               && String.length scalar >= String.length marker
               && String.sub scalar 0 (String.length marker) = marker
            then ""
            else scalar
          in
          assert (reasoning_text events = expected))
    [ "__ENCRYPTED_REASONING__opaque"; "normal _"; "normal __ENCRYPTED_" ];
  (* late tool signature attaches to correct parallel call + replay *)
  (match
     Z.venice_parse_sse
       (sse
          [
            {|{"choices":[{"delta":{"tool_calls":[{"index":0,"id":"call_0","function":{"name":"lookup","arguments":"{\"key\":\"A\"}"}},{"index":1,"id":"call_1","function":{"name":"lookup","arguments":"{\"key\":\"B\"}"}}]},"finish_reason":null}]}|};
            {|{"choices":[{"delta":{"tool_calls":[{"index":0,"thought_signature":"signed-first-call"}]},"finish_reason":null}]}|};
            {|{"choices":[{"delta":{},"finish_reason":"tool_calls"}]}|};
          ])
   with
   | Error e -> failwith e.message
   | Ok events ->
       let call_count =
         List.length
           (List.filter (function Turn.Tool_call _ -> true | _ -> false) events)
       in
       assert (call_count = 2);
       let sigs =
         List.map
           (function
             | Turn.Tool_call { native; _ } -> (
                 match native_venice native with
                 | Some v -> string_field "thoughtSignature" v
                 | None -> None)
             | _ -> None)
           (List.filter
              (function Turn.Tool_call _ -> true | _ -> false)
              events)
       in
       assert (sigs = [ Some "signed-first-call"; None ]));
  (* message signatures, identical answers, empty intervening dropped *)
  let body =
    Z.venice_body venice_request
      [
        Z.Assistant
          {
            text = "42";
            reasoning = None;
            encrypted_reasoning = None;
            reasoning_details = None;
            message_signature = Some "first-signature";
            tool_calls = [];
          };
        Z.Assistant
          {
            text = "";
            reasoning = None;
            encrypted_reasoning = None;
            reasoning_details = None;
            message_signature = None;
            tool_calls = [];
          };
        Z.Assistant
          {
            text = "42";
            reasoning = None;
            encrypted_reasoning = None;
            reasoning_details = None;
            message_signature = Some "second-signature";
            tool_calls = [];
          };
      ]
  in
  (match field "messages" body with
   | Some (Message.Array [ m1; m2 ]) ->
       assert (string_field "thought_signature" m1 = Some "first-signature");
       assert (string_field "thought_signature" m2 = Some "second-signature")
   | _ -> assert false);
  (* signed Claude reasoning merged, final signature kept *)
  (match
     Z.venice_parse_sse
       (sse
          [
            {|{"choices":[{"delta":{"reasoning_content":"Think ","reasoning_details":[{"type":"reasoning.text","text":"Think ","format":"anthropic-claude-v1","index":0}]},"finish_reason":null}]}|};
            {|{"choices":[{"delta":{"reasoning_content":"carefully","reasoning_details":[{"type":"reasoning.text","text":"carefully","format":"anthropic-claude-v1","index":0}]},"finish_reason":null}]}|};
            {|{"choices":[{"delta":{"reasoning_details":[{"type":"reasoning.text","text":"","signature":"claude-signature","format":"anthropic-claude-v1","index":0}]},"finish_reason":null}]}|};
            {|{"choices":[{"delta":{"content":"42"},"finish_reason":"stop"}]}|};
          ])
   with
   | Error e -> failwith e.message
   | Ok events ->
       assert (reasoning_text events = "Think carefully");
       let details =
         List.find_map
           (function
             | Turn.Reasoning_end { native; _ } -> (
                 match native_venice native with
                 | Some v -> field "reasoningDetails" v
                 | None -> None)
             | _ -> None)
           events
       in
       (match details with
        | Some (Message.Array [ d ]) ->
            assert (string_field "text" d = Some "Think carefully");
            assert (string_field "signature" d = Some "claude-signature")
        | _ -> assert false));
  (* cache-write usage mapping + raw native retained *)
  (match
     Z.venice_parse_sse
       (sse
          [
            {|{"choices":[{"delta":{"content":"42"},"finish_reason":"stop"}]}|};
            {|{"choices":[],"usage":{"prompt_tokens":100,"completion_tokens":20,"total_tokens":120,"prompt_tokens_details":{"cached_tokens":40,"cache_creation_input_tokens":30},"completion_tokens_details":{"reasoning_tokens":10}}}|};
          ])
   with
   | Error e -> failwith e.message
   | Ok events -> (
       match
         List.find_map
           (function Turn.Finish { usage; _ } -> Some usage | _ -> None)
           events
       with
       | Some usage -> (
           match usage with
           | Some u ->
               assert (u.inputTokens = Some 100.);
               assert (u.outputTokens = Some 20.);
               assert (u.nonCachedInputTokens = Some 30.);
               assert (u.cacheReadInputTokens = Some 40.);
               assert (u.cacheWriteInputTokens = Some 30.);
               assert (u.reasoningTokens = Some 10.)
           | None -> assert false)
       | None -> assert false));
  (* string errors + streaming validation details *)
  (match
     Z.venice_parse_sse
       (sse
          [
            {|{"error":"Invalid request parameters","issues":[{"message":"Unsupported value","path":["reasoning","effort"]}]}|};
          ])
   with
   | Error e ->
       assert (
         Provider_openai.contains_ci e.message
           "reasoning.effort: Unsupported value")
   | Ok _ -> assert false);
  print_endline "test_provider_zai_venice ok"
