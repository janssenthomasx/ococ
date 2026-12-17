open Ocaml_opencode_lib

let field = Provider_openai.field
let string_field = Provider_openai.string_field

let event_types events = List.map Turn.event_type events

let () =
  (* OpenAI request body *)
  let request =
    {
      (Provider_openai.default_request ~provider:"openai" ~model:"gpt-test"
         [
           Provider_openai.System "be brief";
           Provider_openai.User "hi";
           Provider_openai.Tool_result { id = "call_1"; content = "ok" };
         ])
      with
      Provider_openai.tools =
        [
          {
            Provider_openai.name = "read";
            description = "Read a file";
            input_schema =
              Message.Object
                [ ("type", Message.String "object") ];
            async_ = None;
            native = None;
            freeform = None;
          };
        ];
      tool_choice = Some Provider_openai.Auto;
      max_tokens = Some 100;
      temperature = Some 0.5;
    }
  in
  let body = Provider_openai.body request in
  assert (string_field "model" body = Some "gpt-test");
  assert (field "stream" body = Some (Message.Bool true));
  assert (
    field "stream_options" body
    = Some
        (Message.Object [ ("include_usage", Message.Bool true) ]));
  assert (field "max_completion_tokens" body = Some (Message.Int 100));
  assert (field "store" body = Some (Message.Bool false));
  assert (string_field "tool_choice" body = Some "auto");
  (* OpenAI stream: reasoning, text, tool call, usage, finish *)
  let sse =
    String.concat ""
      [
        "data: {\"choices\":[{\"delta\":{\"reasoning_content\":\"think\"}}]}\n\n";
        "data: {\"choices\":[{\"delta\":{\"content\":\"Hel\"}}]}\n\n";
        "data: {\"choices\":[{\"delta\":{\"content\":\"lo\",\"tool_calls\":[{\"index\":0,\"id\":\"call_1\",\"function\":{\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\"}}]}}]}\n\n";
        "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"\\\"a.txt\\\"}\"}}]},\"finish_reason\":\"tool_calls\"}]}\n\n";
        "data: {\"choices\":[],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":5,\"total_tokens\":15,\"prompt_tokens_details\":{\"cached_tokens\":4},\"completion_tokens_details\":{\"reasoning_tokens\":2}}}\n\n";
        "data: [DONE]\n\n";
      ]
  in
  (match Provider_openai.parse_sse sse with
   | Error e -> failwith ("openai parse: " ^ e.Provider_openai.message)
   | Ok events ->
       assert (
         event_types events
         = [
             "reasoning-start";
             "reasoning-delta";
             "text-start";
             "text-delta";
             "text-delta";
             "tool-input-start";
             "tool-input-delta";
             "tool-input-delta";
             "reasoning-end";
             "tool-input-end";
             "tool-call";
             "text-end";
             "finish";
           ]);
       (match Turn.complete (Turn.fold events) with
        | Ok result ->
            assert (result.finish.reason = Turn.Tool_calls);
            assert (result.tokens.input = 6.);
            assert (result.tokens.cache_read = 4.);
            assert (result.tokens.reasoning = 2.);
            assert (result.tokens.output = 3.)
        | Error message -> failwith message));
  (* OpenAI error frame classification *)
  (match
     Provider_openai.parse_sse
       "data: {\"error\":{\"message\":\"Rate limit reached\",\"code\":\"rate_limit_exceeded\"}}\n\n"
   with
   | Error e -> assert (e.problem = "rate-limit")
   | Ok _ -> assert false);
  (* Anthropic request body *)
  let anthropic_request =
    {
      (Provider_anthropic.default_request ~model:"claude-test"
         [
           Provider_anthropic.User "hi";
           Provider_anthropic.Tool_result
             { id = "toolu_1"; content = "ok"; is_error = false };
         ])
      with
      Provider_anthropic.system = [ "be brief" ];
      tools =
        [
          {
            Provider_openai.name = "read";
            description = "Read a file";
            input_schema =
              Message.Object [ ("type", Message.String "object") ];
            async_ = None;
            native = None;
            freeform = None;
          };
        ];
      tool_choice = Some Provider_anthropic.Auto;
      thinking = Some (Provider_anthropic.Enabled 100);
    }
  in
  let body = Provider_anthropic.body anthropic_request in
  assert (string_field "model" body = Some "claude-test");
  assert (field "max_tokens" body = Some (Message.Int 32_000));
  assert (field "stream" body = Some (Message.Bool true));
  (match field "system" body with
   | Some (Message.Array [ block ]) ->
       assert (string_field "text" block = Some "be brief")
   | _ -> assert false);
  (match field "thinking" body with
   | Some thinking ->
       assert (string_field "type" thinking = Some "enabled");
       (* budget fitted up to the Anthropic minimum *)
       assert (field "budget_tokens" thinking = Some (Message.Int 1024))
   | None -> assert false);
  assert (
    List.assoc_opt "anthropic-version" Provider_anthropic.headers
    = Some "2023-06-01");
  (* Anthropic stream: thinking, text, tool use, usage, stop *)
  let sse =
    String.concat ""
      [
        "event: message_start\ndata: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":8,\"cache_read_input_tokens\":2,\"output_tokens\":1}}}\n\n";
        "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"thinking\",\"thinking\":\"\",\"signature\":\"sig0\"}}\n\n";
        "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"ponder\"}}\n\n";
        "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"signature_delta\",\"signature\":\"sig1\"}}\n\n";
        "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":0}\n\n";
        "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":1,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n";
        "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":1,\"delta\":{\"type\":\"text_delta\",\"text\":\"Hello\"}}\n\n";
        "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":1}\n\n";
        "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":2,\"content_block\":{\"type\":\"tool_use\",\"id\":\"toolu_1\",\"name\":\"read\",\"input\":{}}}\n\n";
        "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":2,\"delta\":{\"type\":\"input_json_delta\",\"partial_json\":\"{\\\"path\\\":\\\"a.txt\\\"}\"}}\n\n";
        "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":2}\n\n";
        "event: message_delta\ndata: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"tool_use\"},\"usage\":{\"output_tokens\":7,\"output_tokens_details\":{\"thinking_tokens\":3}}}\n\n";
        "event: message_stop\ndata: {\"type\":\"message_stop\"}\n\n";
      ]
  in
  (match Provider_anthropic.parse_sse sse with
   | Error e -> failwith ("anthropic parse: " ^ e.Provider_openai.message)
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
       (match Turn.complete (Turn.fold events) with
        | Ok result ->
            assert (result.finish.reason = Turn.Tool_calls);
            assert (result.finish.raw = Some "tool_use");
            assert (result.tokens.input = 8.);
            assert (result.tokens.cache_read = 2.);
            assert (result.tokens.reasoning = 3.);
            assert (result.tokens.output = 4.)
        | Error message -> failwith message));
  (* Anthropic error frame: type prefixed, classified *)
  (match
     Provider_anthropic.parse_sse
       "event: error\ndata: {\"type\":\"error\",\"error\":{\"type\":\"overloaded_error\",\"message\":\"Overloaded\"}}\n\n"
   with
   | Error e ->
       assert (e.message = "overloaded_error: Overloaded");
       assert (e.problem = "internal")
   | Ok _ -> assert false);
  print_endline "test_provider_adapter ok"
