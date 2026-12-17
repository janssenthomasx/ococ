open Ocaml_opencode_lib

let field = Provider_openai.field
let string_field = Provider_openai.string_field

let event_types events = List.map Turn.event_type events

let contents body =
  match field "contents" body with
  | Some (Message.Array items) -> items
  | _ -> assert false

let parts content =
  match field "parts" content with
  | Some (Message.Array items) -> items
  | _ -> assert false

let () =
  (* identity / path / model-id rules *)
  assert (Provider_gemini.adapter = "gemini");
  assert (
    Provider_gemini.default_base_url
    = "https://generativelanguage.googleapis.com/v1beta");
  assert (
    Provider_gemini.path "gemini-3-pro"
    = "/models/gemini-3-pro:streamGenerateContent?alt=sse");
  assert (Provider_gemini.omits_function_call_ids "gemini-2.5-flash");
  assert (Provider_gemini.omits_function_call_ids "gemini-live-2.0-flash");
  assert (not (Provider_gemini.omits_function_call_ids "gemini-3-pro"));
  assert (not (Provider_gemini.omits_function_call_ids "gemma-3-27b"));
  assert (Provider_gemini.routes_legacy_tool_media "gemini-2.5-flash");
  assert (Provider_gemini.routes_legacy_tool_media "gemini-2-5-pro");
  assert (not (Provider_gemini.routes_legacy_tool_media "gemini-3-pro"));
  assert (not (Provider_gemini.routes_legacy_tool_media "gemini-2.50-flash"));
  (* request body: system instruction, contents, tools, generation *)
  let request =
    {
      (Provider_gemini.default_request ~provider:"google"
         ~model:"gemini-3-pro"
         [
           Provider_gemini.User "hi";
           Provider_gemini.System "use <b>bold</b> & co";
           Provider_gemini.Assistant
             {
               text = "calling";
               text_signature = Some "sig-text";
               reasoning = Some "thinking";
               reasoning_signature = Some "sig-thought";
               tool_calls =
                 [
                   {
                     Provider_gemini.id = "call_1";
                     name = "read";
                     input =
                       Message.Object [ ("path", Message.String "a.txt") ];
                     signature = None;
                   };
                   {
                     Provider_gemini.id = "call_2";
                     name = "glob";
                     input = Message.Object [];
                     signature = Some "sig-call";
                   };
                 ];
             };
           Provider_gemini.Tool_result
             { id = "call_1"; name = "read"; content = "file body" };
           Provider_gemini.Tool_result
             { id = "call_2"; name = "glob"; content = "a.txt" };
         ])
      with
      Provider_gemini.system = [ "be brief"; "be kind" ];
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
      tool_choice = Some (Provider_gemini.Function "read");
      max_tokens = Some 1000;
      temperature = Some 0.5;
      top_k = Some 40;
      stop = Some [ "END" ];
      options =
        {
          Provider_gemini.default_options with
          thinking_config =
            Some
              {
                Provider_gemini.thinking_budget = Some 800;
                include_thoughts = None;
                thinking_level = Some "high";
              };
        };
    }
  in
  let body = Provider_gemini.body request in
  assert (field "model" body = None);
  (match field "systemInstruction" body with
   | Some instruction ->
       assert (
         field "parts" instruction
         = Some
             (Message.Array
                [
                  Message.Object [ ("text", Message.String "be brief") ];
                  Message.Object [ ("text", Message.String "be kind") ];
                ]))
   | None -> assert false);
  let turns = contents body in
  (* user+system merged, model, one merged function-response turn *)
  assert (List.length turns = 3);
  let first_parts = parts (List.nth turns 0) in
  assert (List.length first_parts = 2);
  assert (
    string_field "text" (List.nth first_parts 1)
    = Some
        "<system-update>\nuse &lt;b&gt;bold&lt;/b&gt; &amp; co\n</system-update>");
  let model_parts = parts (List.nth turns 1) in
  assert (string_field "role" (List.nth turns 1) = Some "model");
  assert (field "thought" (List.nth model_parts 0) = Some (Message.Bool true));
  assert (
    string_field "thoughtSignature" (List.nth model_parts 0)
    = Some "sig-thought");
  assert (
    string_field "thoughtSignature" (List.nth model_parts 1) = Some "sig-text");
  (* first unsigned call gets the skip sentinel, signed sibling keeps its own *)
  assert (
    string_field "thoughtSignature" (List.nth model_parts 2)
    = Some Provider_gemini.skip_thought_signature_validator);
  assert (
    string_field "thoughtSignature" (List.nth model_parts 3) = Some "sig-call");
  (match field "functionCall" (List.nth model_parts 2) with
   | Some call -> assert (string_field "id" call = Some "call_1")
   | None -> assert false);
  let response_parts = parts (List.nth turns 2) in
  assert (List.length response_parts = 2);
  (match field "functionResponse" (List.nth response_parts 0) with
   | Some response ->
       assert (string_field "id" response = Some "call_1");
       assert (string_field "name" response = Some "read");
       (match field "response" response with
        | Some payload ->
            assert (string_field "content" payload = Some "file body")
        | None -> assert false)
   | None -> assert false);
  (match field "tools" body with
   | Some (Message.Array [ tools ]) -> (
       match field "functionDeclarations" tools with
       | Some (Message.Array [ declaration ]) ->
           assert (string_field "name" declaration = Some "read");
           assert (field "parametersJsonSchema" declaration <> None)
       | _ -> assert false)
   | _ -> assert false);
  (match field "toolConfig" body with
   | Some config -> (
       match field "functionCallingConfig" config with
       | Some calling ->
           assert (string_field "mode" calling = Some "ANY");
           assert (
             field "allowedFunctionNames" calling
             = Some (Message.Array [ Message.String "read" ]))
       | None -> assert false)
   | None -> assert false);
  (match field "generationConfig" body with
   | Some generation ->
       assert (field "maxOutputTokens" generation = Some (Message.Int 1000));
       assert (field "topK" generation = Some (Message.Int 40));
       (match field "thinkingConfig" generation with
        | Some thinking ->
            (* budget 800 > maxTokens/2 -> fitted to 500, floor is
               max(512, 500) = 512; includeThoughts defaults true *)
            assert (
              field "thinkingBudget" thinking = Some (Message.Int 512));
            assert (
              field "includeThoughts" thinking = Some (Message.Bool true));
            assert (string_field "thinkingLevel" thinking = Some "high")
        | None -> assert false)
   | None -> assert false);
  (* gemini 2.5 omits function call/response ids *)
  let legacy =
    Provider_gemini.body
      (Provider_gemini.default_request ~provider:"google"
         ~model:"gemini-2.5-flash"
         [
           Provider_gemini.Assistant
             {
               text = "";
               text_signature = None;
               reasoning = None;
               reasoning_signature = None;
               tool_calls =
                 [
                   {
                     Provider_gemini.id = "call_1";
                     name = "read";
                     input = Message.Object [];
                     signature = Some "sig";
                   };
                 ];
             };
           Provider_gemini.Tool_result
             { id = "call_1"; name = "read"; content = "ok" };
         ])
  in
  let legacy_turns = contents legacy in
  (match field "functionCall" (List.nth (parts (List.nth legacy_turns 0)) 0) with
   | Some call -> assert (field "id" call = None)
   | None -> assert false);
  (match
     field "functionResponse" (List.nth (parts (List.nth legacy_turns 1)) 0)
   with
   | Some response -> assert (field "id" response = None)
   | None -> assert false);
  assert (field "generationConfig" legacy = None);
  assert (field "tools" legacy = None);
  (* stream: thought, text, tool call, usage, STOP with tool calls *)
  let sse =
    String.concat ""
      [
        "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"think\",\"thought\":true,\"thoughtSignature\":\"sig-r\"}]}}]}\n\n";
        "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"Hel\"},{\"text\":\"lo\",\"thoughtSignature\":\"sig-t\"}]}}]}\n\n";
        "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"functionCall\":{\"id\":\"call_1\",\"name\":\"read\",\"args\":{\"path\":\"a.txt\"}},\"thoughtSignature\":\"sig-c\"}]},\"finishReason\":\"STOP\"}],\"usageMetadata\":{\"promptTokenCount\":100,\"toolUsePromptTokenCount\":10,\"cachedContentTokenCount\":30,\"candidatesTokenCount\":20,\"thoughtsTokenCount\":5,\"totalTokenCount\":135}}\n\n";
      ]
  in
  (match Provider_gemini.parse_sse sse with
   | Error e -> failwith e.Provider_openai.message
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
             "tool-call";
             "finish";
           ]);
       (match List.nth events 7 with
        | Turn.Tool_call { id; name; input; native; _ } ->
            assert (id = "call_1" && name = "read");
            assert (
              input
              = Message.Object [ ("path", Message.String "a.txt") ]);
            assert (native <> None)
        | _ -> assert false);
       (match List.nth events 8 with
        | Turn.Finish { finish; usage = Some usage; _ } ->
            assert (finish.Turn.reason = Turn.Tool_calls);
            assert (finish.Turn.raw = Some "STOP");
            assert (usage.Turn.inputTokens = Some 110.);
            assert (usage.Turn.nonCachedInputTokens = Some 80.);
            assert (usage.Turn.cacheReadInputTokens = Some 30.);
            assert (usage.Turn.outputTokens = Some 25.);
            assert (usage.Turn.reasoningTokens = Some 5.);
            assert (usage.Turn.totalTokens = Some 135.)
        | _ -> assert false));
  (* prompt feedback block -> content-filter finish *)
  (match
     Provider_gemini.parse_sse
       "data: {\"promptFeedback\":{\"blockReason\":\"SAFETY\",\"blockReasonMessage\":\"blocked\"}}\n\n"
   with
   | Ok [ Turn.Finish { finish; native; _ } ] ->
       assert (finish.Turn.reason = Turn.Content_filter);
       assert (finish.Turn.raw = Some "SAFETY");
       assert (native <> None)
   | Ok _ -> assert false
   | Error e -> failwith e.Provider_openai.message);
  (* finish reason mapping *)
  assert (
    Provider_gemini.map_finish_reason (Some "MAX_TOKENS") false = Turn.Length);
  assert (
    Provider_gemini.map_finish_reason (Some "SAFETY") false
    = Turn.Content_filter);
  assert (
    Provider_gemini.map_finish_reason (Some "RECITATION") true
    = Turn.Content_filter);
  assert (Provider_gemini.map_finish_reason None false = Turn.Unknown);
  assert (Provider_gemini.map_finish_reason None true = Turn.Tool_calls);
  assert (
    Provider_gemini.map_finish_reason (Some "SOMETHING_NEW") false
    = Turn.Unknown);
  (* error finish reason: recoverable vs invalid output *)
  (match
     Provider_gemini.parse_sse
       "data: {\"candidates\":[{\"finishReason\":\"MALFORMED_FUNCTION_CALL\"}]}\n\n"
   with
   | Error e ->
       assert (e.Provider_openai.problem = "incomplete-stream");
       assert (e.Provider_openai.message = "Gemini stopped with MALFORMED_FUNCTION_CALL")
   | Ok _ -> assert false);
  (match
     Provider_gemini.parse_sse
       "data: {\"candidates\":[{\"finishReason\":\"NO_IMAGE\"}]}\n\n"
   with
   | Error e -> assert (e.Provider_openai.problem = "invalid-output")
   | Ok _ -> assert false);
  (* provider error event classification *)
  (match
     Provider_gemini.parse_sse
       "data: {\"error\":{\"code\":429,\"message\":\"Quota exceeded\",\"status\":\"RESOURCE_EXHAUSTED\"}}\n\n"
   with
   | Error e ->
       assert (e.Provider_openai.status = Some 429);
       assert (e.Provider_openai.problem = "quota")
   | Ok _ -> assert false);
  (match
     Provider_gemini.parse_sse
       "data: {\"error\":{\"code\":400,\"message\":\"API key not valid\",\"status\":\"INVALID_ARGUMENT\"}}\n\n"
   with
   | Error e -> assert (e.Provider_openai.status = Some 400)
   | Ok _ -> assert false);
  (* duplicate supplier call id: second call gets a generated id *)
  let dup_sse =
    "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"functionCall\":{\"id\":\"call_1\",\"name\":\"read\",\"args\":{}}},{\"functionCall\":{\"id\":\"call_1\",\"name\":\"read\",\"args\":{}}}]},\"finishReason\":\"STOP\"}]}\n\n"
  in
  (match Provider_gemini.parse_sse dup_sse with
   | Ok events -> (
       let calls =
         List.filter_map
           (function Turn.Tool_call { id; _ } -> Some id | _ -> None)
           events
       in
       match calls with
       | [ first; second ] ->
           assert (first = "call_1");
           assert (second <> "call_1")
       | _ -> assert false)
   | Error e -> failwith e.Provider_openai.message);
  (* unknown parts are skipped, strict role is enforced *)
  (match
     Provider_gemini.parse_sse
       "data: {\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"executableCode\":{\"code\":\"x\"}},{\"text\":\"ok\"}]},\"finishReason\":\"STOP\"}]}\n\n"
   with
   | Ok events ->
       assert (
         event_types events = [ "text-start"; "text-delta"; "text-end"; "finish" ])
   | Error e -> failwith e.Provider_openai.message);
  (match
     Provider_gemini.parse_sse
       "data: {\"candidates\":[{\"content\":{\"role\":\"assistant\",\"parts\":[{\"text\":\"ok\"}]}}]}\n\n"
   with
   | Error _ -> ()
   | Ok _ -> assert false);
  (* continued usage: first input retained, output summed *)
  let parser = Provider_gemini.create_parser () in
  let feed payload =
    match Provider_gemini.step parser payload with
    | Ok events -> events
    | Error e -> failwith e.Provider_openai.message
  in
  ignore
    (feed
       "{\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"a\"}]}}],\"usageMetadata\":{\"promptTokenCount\":100,\"candidatesTokenCount\":10,\"thoughtsTokenCount\":2}}");
  ignore (Provider_gemini.next_request parser);
  ignore
    (feed
       "{\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"b\"}]},\"finishReason\":\"STOP\"}],\"usageMetadata\":{\"promptTokenCount\":120,\"candidatesTokenCount\":7,\"thoughtsTokenCount\":1}}");
  (match Provider_gemini.finish_events parser with
   | [ Turn.Text_end _; Turn.Finish { usage = Some usage; _ } ] ->
       assert (usage.Turn.inputTokens = Some 100.);
       assert (usage.Turn.outputTokens = Some 20.);
       assert (usage.Turn.reasoningTokens = Some 3.)
   | _ -> assert false);
  print_endline "test_provider_gemini ok"
