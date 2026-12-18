open Ocaml_opencode_lib

let field = Provider_responses.field
let string_field = Provider_responses.string_field
let event_types events = List.map Turn.event_type events

let () =
  assert (Provider_responses.adapter = "openai-responses");
  assert (Provider_responses.path = "/responses");
  assert (
    Provider_responses.default_base_url = "https://api.openai.com/v1");
  (* Request body: developer system, input_text, assistant replay,
     function_call_output, strict:false tools, generation options. *)
  let request =
    {
      (Provider_responses.default_request ~provider:"openai"
         ~model:"gpt-test"
         [
           Provider_openai.User "hi";
           Provider_openai.Assistant
             {
               text = "calling";
               reasoning = Some "think";
               reasoning_parts = [];
               tool_calls =
                 [
                   {
                     Provider_openai.id = "call_1";
                     name = "read";
                     input =
                       Message.Object
                         [ ("path", Message.String "a.txt") ];
                     native = None;
                   };
                 ];
             };
           Provider_openai.Tool_result { id = "call_1"; content = "ok" };
         ])
      with
      Provider_responses.system = [ "be brief" ];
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
      tool_choice = Some (Provider_openai.Function "read");
      max_output_tokens = Some 100;
      temperature = Some 0.5;
      reasoning_mode = Some "pro";
      context_management = [ Some 1000 ];
      options =
        {
          Provider_responses.default_options with
          store = Some false;
          reasoning_effort = Some "high";
          reasoning_summary = Some "auto";
          include_ = Some [ "reasoning.encrypted_content" ];
          text_verbosity = Some "low";
          service_tier = Some "priority";
          truncation = Some "disabled";
        };
    }
  in
  let body = Provider_responses.body request in
  assert (string_field "model" body = Some "gpt-test");
  assert (field "stream" body = Some (Message.Bool true));
  assert (field "max_output_tokens" body = Some (Message.Int 100));
  assert (field "store" body = Some (Message.Bool false));
  assert (string_field "service_tier" body = Some "priority");
  assert (string_field "truncation" body = Some "disabled");
  (match field "input" body with
   | Some (Message.Array items) ->
       let kinds =
         List.map
           (fun item ->
             ( string_field "type" item,
               string_field "role" item ))
           items
       in
       assert (
         kinds
         = [
             (Some "message", Some "developer");
             (Some "message", Some "user");
             (Some "reasoning", None);
             (Some "message", Some "assistant");
             (Some "function_call", None);
             (Some "function_call_output", None);
           ]);
       let call = List.nth items 4 in
       assert (string_field "call_id" call = Some "call_1");
       assert (
         string_field "arguments" call = Some "{\"path\":\"a.txt\"}");
       assert (string_field "status" call = Some "completed")
   | _ -> assert false);
  (match field "tools" body with
   | Some (Message.Array [ tool ]) ->
       assert (string_field "type" tool = Some "function");
       assert (field "strict" tool = Some (Message.Bool false))
   | _ -> assert false);
  (match field "tool_choice" body with
   | Some choice ->
       assert (string_field "type" choice = Some "function");
       assert (string_field "name" choice = Some "read")
   | None -> assert false);
  (match field "reasoning" body with
   | Some reasoning ->
       assert (string_field "effort" reasoning = Some "high");
       assert (string_field "summary" reasoning = Some "auto");
       assert (string_field "mode" reasoning = Some "pro")
   | None -> assert false);
  (match field "context_management" body with
   | Some (Message.Array [ entry ]) ->
       assert (string_field "type" entry = Some "compaction");
       assert (field "compact_threshold" entry = Some (Message.Int 1000))
   | _ -> assert false);
  (* No tools: tool_choice is omitted entirely. *)
  let bare =
    Provider_responses.body
      {
        (Provider_responses.default_request ~provider:"openai"
           ~model:"gpt-test" [ Provider_openai.User "hi" ])
        with
        Provider_responses.tool_choice = Some Provider_openai.Auto;
      }
  in
  assert (field "tool_choice" bare = None);
  assert (field "tools" bare = None);
  (* Stream: reasoning summary, text, function call, usage, finish. *)
  let sse =
    String.concat ""
      [
        "event: response.created\n";
        "data: {\"type\":\"response.created\",\"response\":{\"id\":\"resp_1\"}}\n\n";
        "data: {\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[],\"encrypted_content\":\"enc\"}}\n\n";
        "data: {\"type\":\"response.reasoning_summary_text.delta\",\"item_id\":\"rs_1\",\"summary_index\":0,\"delta\":\"think\"}\n\n";
        "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"think\"}],\"encrypted_content\":\"enc\"}}\n\n";
        "data: {\"type\":\"response.output_item.added\",\"output_index\":1,\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"content\":[]}}\n\n";
        "data: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"Hel\"}\n\n";
        "data: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"lo\"}\n\n";
        "data: {\"type\":\"response.output_item.done\",\"output_index\":1,\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Hello\"}]}}\n\n";
        "data: {\"type\":\"response.output_item.added\",\"output_index\":2,\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"\"}}\n\n";
        "data: {\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_1\",\"delta\":\"{\\\"path\\\":\"}\n\n";
        "data: {\"type\":\"response.function_call_arguments.done\",\"item_id\":\"fc_1\",\"arguments\":\"{\\\"path\\\":\\\"a.txt\\\"}\"}\n\n";
        "data: {\"type\":\"response.output_item.done\",\"output_index\":2,\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"a.txt\\\"}\",\"status\":\"completed\"}}\n\n";
        "data: {\"type\":\"response.future_event\",\"whatever\":true}\n\n";
        "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"service_tier\":\"priority\",\"output\":[],\"usage\":{\"input_tokens\":10,\"input_tokens_details\":{\"cached_tokens\":4,\"cache_write_tokens\":1},\"output_tokens\":5,\"output_tokens_details\":{\"reasoning_tokens\":2},\"total_tokens\":15}}}\n\n";
      ]
  in
  (match Provider_responses.parse_sse sse with
   | Error e -> failwith ("responses parse: " ^ e.Provider_openai.message)
   | Ok events ->
       assert (
         event_types events
         = [
             "reasoning-start";
             "reasoning-delta";
             "reasoning-end";
             "text-start";
             "text-delta";
             "text-delta";
             "text-end";
             "tool-input-start";
             "tool-input-delta";
             "tool-input-delta";
             "tool-input-end";
             "tool-call";
             "finish";
           ]);
       (match Turn.complete (Turn.fold events) with
        | Ok result ->
            assert (result.finish.reason = Turn.Tool_calls);
            assert (Turn.text (Turn.fold events) = "Hello");
            assert (result.tokens.input = 5.);
            assert (result.tokens.cache_read = 4.);
            assert (result.tokens.cache_write = 1.);
            assert (result.tokens.reasoning = 2.);
            assert (result.tokens.output = 3.)
        | Error message -> failwith message));
  (* Incomplete: max_output_tokens maps to length. *)
  let incomplete =
    "data: {\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_2\",\"incomplete_details\":{\"reason\":\"max_output_tokens\"},\"usage\":{\"input_tokens\":3,\"output_tokens\":9,\"total_tokens\":12}}}\n\n"
  in
  (match Provider_responses.parse_sse incomplete with
   | Ok [ Turn.Finish { finish; usage; _ } ] ->
       assert (finish.reason = Turn.Length);
       assert (finish.raw = Some "max_output_tokens");
       assert (
         Option.bind usage (fun u -> u.Turn.totalTokens) = Some 12.)
   | Ok _ -> assert false
   | Error e -> failwith e.Provider_openai.message);
  (* Refusal text becomes content-filter with raw refusal. *)
  let refusal =
    String.concat ""
      [
        "data: {\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"role\":\"assistant\",\"content\":[]}}\n\n";
        "data: {\"type\":\"response.refusal.delta\",\"item_id\":\"msg_1\",\"delta\":\"no\"}\n\n";
        "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_3\",\"output\":[]}}\n\n";
      ]
  in
  (match Provider_responses.parse_sse refusal with
   | Ok events -> (
       match Turn.complete (Turn.fold events) with
       | Ok result ->
           assert (result.finish.reason = Turn.Content_filter);
           assert (result.finish.raw = Some "refusal")
       | Error message -> failwith message)
   | Error e -> failwith e.Provider_openai.message);
  (* Bad tool JSON becomes tool-input-error, still tool-calls. *)
  let bad_tool =
    String.concat ""
      [
        "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_9\",\"name\":\"read\",\"arguments\":\"{oops\"}}\n\n";
        "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_4\",\"output\":[]}}\n\n";
      ]
  in
  (match Provider_responses.parse_sse bad_tool with
   | Ok events ->
       assert (
         event_types events
         = [
             "tool-input-start";
             "tool-input-end";
             "tool-input-error";
             "finish";
           ]);
       (match Turn.complete (Turn.fold events) with
        | Ok result -> assert (result.finish.reason = Turn.Tool_calls)
        | Error message -> failwith message)
   | Error e -> failwith e.Provider_openai.message);
  (* response.failed: code-prefixed message, classified. *)
  let failed =
    "data: {\"type\":\"response.failed\",\"response\":{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"Slow down\"}}}\n\n"
  in
  (match Provider_responses.parse_sse failed with
   | Error e ->
       assert (e.Provider_openai.message = "rate_limit_exceeded: Slow down");
       assert (e.Provider_openai.problem = "rate-limit");
       assert (e.Provider_openai.code = Some "rate_limit_exceeded")
   | Ok _ -> assert false);
  (* Top-level error event with numeric status. *)
  let error_event =
    "data: {\"type\":\"error\",\"status\":401,\"code\":\"invalid_api_key\",\"message\":\"Incorrect API key\"}\n\n"
  in
  (match Provider_responses.parse_sse error_event with
   | Error e ->
       assert (e.Provider_openai.problem = "auth");
       assert (e.Provider_openai.status = Some 401)
   | Ok _ -> assert false);
  (* Missing item_id is a hard event error. *)
  let missing =
    "data: {\"type\":\"response.output_text.delta\",\"delta\":\"x\"}\n\n"
  in
  (match Provider_responses.parse_sse missing with
   | Error e ->
       assert (
         e.Provider_openai.message
         = "response.output_text.delta is missing item_id")
   | Ok _ -> assert false);
  print_endline "test_provider_responses ok"
