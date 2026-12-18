(* par62 provider deep scan regressions. *)

open Ocaml_opencode_lib

let assert_eq_int expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "expected %d, got %d" expected actual)

let () =
  (* fitThinkingBudget: at/below half passes through, above caps at
     max(minimum, floor(max/2)); no limit passes through. *)
  assert_eq_int 500 (Provider_anthropic.fit_thinking_budget 500 32_000);
  assert_eq_int 16_000 (Provider_anthropic.fit_thinking_budget 20_000 32_000);
  assert_eq_int 0 (Provider_anthropic.fit_thinking_budget 0 32_000);
  assert_eq_int (-1) (Provider_anthropic.fit_thinking_budget (-1) 32_000);
  assert_eq_int 1_024 (Provider_anthropic.fit_thinking_budget 5_000 1_500);
  assert_eq_int 500 (Provider_bedrock.fit_thinking_budget 500 None);
  (* scrubToolCallID *)
  assert (Provider_anthropic.scrub_tool_call_id "call.1/x y" = "call_1_x_y");
  assert (Provider_anthropic.scrub_tool_call_id "call_1-x" = "call_1-x");
  (* gateway code label: [^:\n] must exclude newline, not the
     letter n, so a Console prefix still yields its code. *)
  let reason =
    Provider_error.classify_provider_failure
      ~message:"Console: [insufficient_quota] out of credit" ~status:429 ()
  in
  assert (reason.Provider_error.tag = "QuotaExceeded");
  (* Bedrock classify has no shortcut table: AccessDenied without
     status/body is Provider-unknown; the exception type reaches
     codes only through the raw body. *)
  let denied =
    Provider_bedrock.classify ~message:"denied" ~code:"AccessDeniedException"
      ()
  in
  assert (denied.Provider_openai.problem = "unknown");
  let throttled =
    Provider_bedrock.classify ~message:"slow down" ~status:400
      ~raw_body:
        {|{"exception":{"type":"ThrottlingException","details":{"message":"slow down"}}}|}
      ()
  in
  assert (throttled.Provider_openai.problem = "rate-limit");
  (* Mistral-on-Bedrock ids: content tool results normalize too,
     and only mistral. models project. *)
  let messages =
    [
      Provider_bedrock.Assistant
        {
          text = "";
          reasoning = None;
          signature = None;
          redacted = None;
          tool_calls =
            [
              {
                Provider_openai.id = "call_abcdefghijklmnop";
                name = "read";
                input = Message.Object [];
                native = None;
              };
            ];
        };
      Provider_bedrock.Tool_result_content
        {
          id = "call_abcdefghijklmnop";
          content = [ Ai_core.Content_part.Text "ok" ];
          is_error = false;
        };
    ]
  in
  (match
     Provider_bedrock.project_mistral_tool_ids "mistral.mistral-large" messages
   with
   | [
       Provider_bedrock.Assistant { tool_calls = [ call ]; _ };
       Provider_bedrock.Tool_result_content { id; _ };
     ] ->
       assert (call.Provider_openai.id = id);
       assert (String.length id = 9)
   | _ -> assert false);
  (match Provider_bedrock.project_mistral_tool_ids "amazon.nova" messages with
   | [
       Provider_bedrock.Assistant { tool_calls = [ call ]; _ };
       Provider_bedrock.Tool_result_content { id; _ };
     ] ->
       assert (call.Provider_openai.id = "call_abcdefghijklmnop");
       assert (id = "call_abcdefghijklmnop")
   | _ -> assert false);
  (* env credential names override catalog setup values *)
  assert (
    Provider_env.credential_env_names "azure"
      [ "AZURE_RESOURCE_NAME"; "AZURE_API_KEY" ]
    = [
        "AZURE_API_KEY";
        "AZURE_COGNITIVE_SERVICES_API_KEY";
        "AZURE_OPENAI_API_KEY";
      ]);
  assert (
    Provider_env.credential_env_names "some-provider" [ "SOME_KEY" ]
    = [ "SOME_KEY" ]);
  (* OpenAI chat stream: error:null ignored, usage:null keeps the
     previous usage, length drops tool calls, pending tools error,
     late tool deltas error, id-matched merge without index. *)
  let sse payloads =
    String.concat ""
      (List.map (fun p -> "data: " ^ p ^ "\n\n") payloads)
    ^ "data: [DONE]\n\n"
  in
  (match
     Provider_openai.parse_sse
       (sse
          [
            {|{"error":null,"choices":[{"delta":{"content":"hi"},"finish_reason":null}],"usage":{"prompt_tokens":3,"completion_tokens":1}}|};
            {|{"error":null,"choices":[{"delta":{},"finish_reason":"stop"}],"usage":null}|};
          ])
   with
   | Ok events ->
       let finishes =
         List.filter_map
           (function Turn.Finish { usage; _ } -> Some usage | _ -> None)
           events
       in
       (match finishes with
        | [ Some usage ] -> assert (usage.Turn.inputTokens = Some 3.)
        | _ -> assert false)
   | Error e -> failwith e.Provider_openai.message);
  (match
     Provider_openai.parse_sse
       (sse
          [
            {|{"choices":[{"delta":{"tool_calls":[{"index":0,"id":"call_1","function":{"name":"read","arguments":"{}"}}]},"finish_reason":"length"}]}|};
          ])
   with
   | Ok events ->
       assert (
         not
           (List.exists
              (function Turn.Tool_call _ -> true | _ -> false)
              events))
   | Error e -> failwith e.Provider_openai.message);
  (match
     Provider_openai.parse_sse
       (sse
          [
            {|{"choices":[{"delta":{"tool_calls":[{"index":0,"function":{"arguments":"{}"}}]},"finish_reason":"tool_calls"}]}|};
          ])
   with
   | Error e ->
       assert (
         e.Provider_openai.message
         = "OpenAI Chat tool call delta is missing id or name")
   | Ok _ -> assert false);
  (match
     Provider_openai.parse_sse
       (sse
          [
            {|{"choices":[{"delta":{"content":"x"},"finish_reason":"stop"}]}|};
            {|{"choices":[{"delta":{"tool_calls":[{"id":"call_1","function":{"name":"read","arguments":"{}"}}]},"finish_reason":null}]}|};
          ])
   with
   | Error e ->
       assert (
         e.Provider_openai.message
         = "OpenAI Chat received content after the finish reason")
   | Ok _ -> assert false);
  (match
     Provider_openai.parse_sse
       (sse
          [
            {|{"choices":[{"delta":{"tool_calls":[{"id":"call_a","function":{"name":"read","arguments":"{\"a\""}}]},"finish_reason":null}]}|};
            {|{"choices":[{"delta":{"tool_calls":[{"id":"call_b","function":{"name":"grep","arguments":"{}"}}]},"finish_reason":null}]}|};
            {|{"choices":[{"delta":{"tool_calls":[{"id":"call_a","function":{"arguments":":1}"}}]},"finish_reason":"tool_calls"}]}|};
          ])
   with
   | Ok events ->
       let calls =
         List.filter_map
           (function
             | Turn.Tool_call { id; name; _ } -> Some (id, name) | _ -> None)
           events
       in
       assert (calls = [ ("call_a", "read"); ("call_b", "grep") ])
   | Error e -> failwith e.Provider_openai.message);
  (* Mistral empty schema verbatim; error:null ignored *)
  let tool =
    {
      Provider_openai.name = "read";
      description = "Read";
      input_schema = Message.Object [];
      async_ = None;
      native = None;
      freeform = None;
    }
  in
  let lowered = Provider_mistral.lower_tool tool in
  (match Provider_openai.field "function" lowered with
   | Some fn ->
       assert (Provider_openai.field "parameters" fn = Some (Message.Object []))
   | None -> assert false);
  (match
     Provider_mistral.parse_sse
       (sse
          [
            {|{"error":null,"choices":[{"delta":{"content":"hi"},"finish_reason":"stop"}]}|};
          ])
   with
   | Ok _ -> ()
   | Error e -> failwith e.Provider_openai.message);
  (* Anthropic untyped error frame + message_stop closes open text *)
  (match
     Provider_anthropic.parse_sse
       "data: {\"error\":{\"type\":\"overloaded_error\",\"message\":\"busy\"}}\n\n"
   with
   | Error _ -> ()
   | Ok _ -> assert false);
  (match
     Provider_anthropic.parse_sse
       (String.concat ""
          [
            "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"hi\"}}\n\n";
            "data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":1}}\n\n";
            "data: {\"type\":\"message_stop\"}\n\n";
          ])
   with
   | Ok events ->
       assert (
         List.exists (function Turn.Text_end _ -> true | _ -> false) events)
   | Error e -> failwith e.Provider_openai.message);
  (* Gemini usageMetadata:null keeps previous usage *)
  (match
     Provider_gemini.parse_sse
       (String.concat ""
          [
            "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"hi\"}]}}],\"usageMetadata\":{\"promptTokenCount\":5,\"candidatesTokenCount\":2}}\n\n";
            "data: {\"candidates\":[{\"finishReason\":\"STOP\",\"content\":{\"role\":\"model\",\"parts\":[]}}],\"usageMetadata\":null}\n\n";
          ])
   with
   | Ok events ->
       let finishes =
         List.filter_map
           (function Turn.Finish { usage; _ } -> Some usage | _ -> None)
           events
       in
       (match finishes with
        | [ Some usage ] -> assert (usage.Turn.inputTokens = Some 5.)
        | _ -> assert false)
   | Error e -> failwith e.Provider_openai.message);
  print_endline "test_par62 ok"
