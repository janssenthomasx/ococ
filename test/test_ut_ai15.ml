(* Ported from opencode packages/ai/test/tool-stream.test.ts (all
   12 cases), llm.test.ts (constructors), media-outcomes.test.ts
   (8 rows + 3 collect), api-media.test.ts (6 cases),
   compaction-http.test.ts (checkpoint replay shape) and
   stream-sequence.test.ts (chunk-size equivalence), read as text
   only. Plus runner wiring: async fold/mark, job classification,
   transport merge. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
let eq name a b = check name (Json.equal a b)
module TS = Ai_tool_stream
module L = Ai_llm_request
module M = Ai_media_outcomes
module T = Ai_request_transport

let events_json events = Json.Array (List.map TS.event_to_json events)

let () =
  (* --- tool-stream --- *)
  let first =
    match
      TS.append_or_start ~adapter:"test-route" TS.empty "0"
        { TS.d_id = Some "call_1"; d_name = Some "lookup"; d_text = {|{"query"|} }
        ~missing:"missing tool"
    with
    | Ok value -> value
    | Error e -> failwith e
  in
  eq "ts first events" (events_json (snd first))
    (j
       {|[{"type":"tool-input-start","id":"call_1","name":"lookup"},{"type":"tool-input-delta","id":"call_1","name":"lookup","text":"{\"query\"","input":{}}]|});
  let second =
    match
      TS.append_or_start ~adapter:"test-route" (fst first) "0"
        { TS.d_id = None; d_name = None; d_text = {|:"weather"}|} }
        ~missing:"missing tool"
    with
    | Ok value -> value
    | Error e -> failwith e
  in
  eq "ts second events" (events_json (snd second))
    (j
       {|[{"type":"tool-input-delta","id":"call_1","name":"lookup","text":":\"weather\"}","input":{"query":"weather"}}]|});
  (match TS.finish ~adapter:"test-route" (fst second) "0" () with
   | Ok (state, events) ->
       check "ts finished empty" (state = []);
       eq "ts finished events" (events_json events)
         (j
            {|[{"type":"tool-input-end","id":"call_1","name":"lookup"},{"type":"tool-call","id":"call_1","name":"lookup","input":{"query":"weather"}}]|})
   | Error e -> failwith e);
  (* cumulative partial string *)
  (match
     TS.append_or_start ~adapter:"test-route" TS.empty "0"
       { TS.d_id = Some "call_1"; d_name = Some "lookup"; d_text = {|{"query":"wea|} }
       ~missing:"missing tool"
   with
   | Ok (_, events) ->
       eq "ts partial string"
         (TS.event_to_json (List.hd (List.rev events)))
         (j
            {|{"type":"tool-input-delta","id":"call_1","name":"lookup","text":"{\"query\":\"wea","input":{"query":"wea"}}|})
   | Error e -> failwith e);
  (* unparseable partial defaults {} *)
  (match
     TS.append_or_start ~adapter:"test-route" TS.empty "0"
       { TS.d_id = Some "call_1"; d_name = Some "lookup"; d_text = "x" }
       ~missing:"missing tool"
   with
   | Ok (_, events) ->
       eq "ts partial default" (events_json events)
         (j
            {|[{"type":"tool-input-start","id":"call_1","name":"lookup"},{"type":"tool-input-delta","id":"call_1","name":"lookup","text":"x","input":{}}]|})
   | Error e -> failwith e);
  (* empty identity deltas keep accumulated *)
  let kept =
    let first =
      match
        TS.append_or_start ~adapter:"test-route" TS.empty "0"
          { TS.d_id = Some "call_1"; d_name = Some "lookup"; d_text = {|{"query"|} }
          ~missing:"missing tool"
      with
      | Ok (state, _) -> state
      | Error e -> failwith e
    in
    match
      TS.append_or_start ~adapter:"test-route" first "0"
        { TS.d_id = Some ""; d_name = Some ""; d_text = {|:"weather"}|} }
        ~missing:"missing tool"
    with
    | Ok (state, _) -> state
    | Error e -> failwith e
  in
  (match TS.finish ~adapter:"test-route" kept "0" () with
   | Ok (_, events) ->
       eq "ts kept identity" (events_json events)
         (j
            {|[{"type":"tool-input-end","id":"call_1","name":"lookup"},{"type":"tool-call","id":"call_1","name":"lookup","input":{"query":"weather"}}]|})
   | Error e -> failwith e);
  (* appendExisting missing *)
  (match
     TS.append_existing ~adapter:"test-route" TS.empty "0" "{}"
       ~missing:"missing tool"
   with
   | Error message -> check "ts appendExisting error" (message = "missing tool")
   | Ok _ -> failwith "FAIL: ts appendExisting should fail");
  (* final override *)
  let tools =
    TS.start TS.empty "item_1" ~id:"call_1" ~name:"lookup"
      ~input:{|{"query":"partial"}|} ()
  in
  (match
     TS.finish ~adapter:"test-route" tools "item_1"
       ~final:{|{"query":"final"}|} ()
   with
   | Ok (state, events) ->
       check "ts override empty" (state = []);
       eq "ts override events" (events_json events)
         (j
            {|[{"type":"tool-input-end","id":"call_1","name":"lookup"},{"type":"tool-call","id":"call_1","name":"lookup","input":{"query":"final"}}]|})
   | Error e -> failwith e);
  (* incomplete / malformed escapes / invalid final *)
  List.iter
    (fun raw ->
      let tools =
        TS.start TS.empty "item_1" ~id:"call_1" ~name:"lookup" ~input:raw ()
      in
      match TS.finish ~adapter:"test-route" tools "item_1" () with
      | Ok (_, events) ->
          eq ("ts invalid " ^ raw) (events_json events)
            (Json.Array
               [
                 j {|{"type":"tool-input-end","id":"call_1","name":"lookup"}|};
                 Json.Object
                   [
                     ("type", Json.String "tool-input-error");
                     ("id", Json.String "call_1");
                     ("name", Json.String "lookup");
                     ("raw", Json.String raw);
                   ];
               ])
      | Error e -> failwith e)
    [ {|{"query":"partial|}; {|{"path":"A\H","text":"first\tsecond"}|}; "invalid" ];
  (* parallel valid + invalid *)
  let tools =
    TS.start TS.empty "0" ~id:"call_valid" ~name:"lookup"
      ~input:{|{"query":"weather"}|} ()
  in
  let tools =
    TS.start tools "1" ~id:"call_invalid" ~name:"lookup"
      ~input:{|{"query":"partial|} ()
  in
  (match TS.finish_all ~adapter:"test-route" tools with
   | Ok (state, events) ->
       check "ts parallel empty" (state = []);
       eq "ts parallel events" (events_json events)
         (j
            {|[{"type":"tool-input-end","id":"call_valid","name":"lookup"},{"type":"tool-call","id":"call_valid","name":"lookup","input":{"query":"weather"}},{"type":"tool-input-end","id":"call_invalid","name":"lookup"},{"type":"tool-input-error","id":"call_invalid","name":"lookup","raw":"{\"query\":\"partial"}]|})
   | Error e -> failwith e);
  (* provider-executed malformed is terminal *)
  let tools =
    TS.start TS.empty "item_1" ~id:"call_1" ~name:"web_search"
      ~input:{|{"query":"partial|} ~provider_executed:true ()
  in
  check "ts provider malformed fails"
    (match TS.finish ~adapter:"test-route" tools "item_1" () with
     | Error _ -> true
     | Ok _ -> false);
  (* providerExecuted preserved, all cleared *)
  let tools =
    TS.start TS.empty "0" ~id:"call_1" ~name:"lookup" ~input:"{}" ()
  in
  let tools =
    TS.start tools "1" ~id:"call_2" ~name:"web_search"
      ~input:{|{"query":"docs"}|} ~provider_executed:true ()
  in
  (match TS.finish_all ~adapter:"test-route" tools with
   | Ok (state, events) ->
       check "ts provider empty" (state = []);
       eq "ts provider events" (events_json events)
         (j
            {|[{"type":"tool-input-end","id":"call_1","name":"lookup"},{"type":"tool-call","id":"call_1","name":"lookup","input":{}},{"type":"tool-input-end","id":"call_2","name":"web_search"},{"type":"tool-call","id":"call_2","name":"web_search","input":{"query":"docs"},"providerExecuted":true}]|})
   | Error e -> failwith e);

  (* --- llm constructors --- *)
  let namespace =
    L.Namespace
      {
        name = "crm";
        description = Some "Customer management";
        tools =
          [
            L.Tool
              {
                name = "lookup";
                description = "Look up a customer";
                input_schema = j {|{"type":"object"}|};
                async_ = None;
              };
            L.Namespace
              {
                name = "orders";
                description = None;
                tools =
                  [
                    L.Tool
                      {
                        name = "list";
                        description = "List orders";
                        input_schema = j {|{"type":"object"}|};
                        async_ = None;
                      };
                  ];
              };
          ];
      }
  in
  eq "llm namespace roundtrip"
    (L.tool_entry_to_json (L.tool_entry_of_json (L.tool_entry_to_json namespace)))
    (L.tool_entry_to_json namespace);
  let request =
    L.make_request ~model_id:"fake-model" ~provider:"fake"
      ~system:"You are concise." ~prompt:"Say hello." ()
  in
  check "llm kind" (request.kind = "language");
  check "llm system"
    (request.system = [ j {|{"type":"text","text":"You are concise."}|} ]);
  check "llm prompt message"
    ((List.hd request.messages).role = "user"
    && (List.hd request.messages).content
       = [ j {|{"type":"text","text":"Say hello."}|} ]);
  check "llm defaults" (request.max_tokens = None && request.tools = []);
  check "llm generation fields"
    (L.generation_option_fields
    = [
        "maxTokens"; "temperature"; "topP"; "topK"; "frequencyPenalty";
        "presencePenalty"; "seed"; "stop";
      ]);
  check "llm tool choice modes"
    (L.tool_choice_of_string "auto" = Ok L.Auto
    && L.tool_choice_of_string "none" = Ok L.None_choice
    && L.tool_choice_of_string "required" = Ok L.Required
    && L.tool_choice_to_json (L.Tool_named "required")
       = j {|{"type":"tool","name":"required"}|});
  (match L.tool_choice_of_string "lookup" with
   | Error message ->
       check "llm tool choice error"
         (message = {|force a tool with { type: "tool", name: "lookup" }|})
   | Ok _ -> failwith "FAIL: llm tool choice string");
  eq "llm result text" (L.tool_result_value (Json.String "22C"))
    (j {|{"type":"text","value":"22C"}|});
  eq "llm result json" (L.tool_result_value (j {|{"temperature":72}|}))
    (j {|{"type":"json","value":{"temperature":72}}|});
  eq "llm result json string"
    (L.tool_result_value ~result_type:"json" (Json.String "22C"))
    (j {|{"type":"json","value":"22C"}|});
  eq "llm tool part"
    (L.tool_result_part ~id:"call_1" ~name:"lookup" (j {|{"temperature":72}|}))
    (j
       {|{"type":"tool-result","id":"call_1","name":"lookup","result":{"type":"json","value":{"temperature":72}}}|});
  let update =
    L.system_message [ L.text_part ~cache:"ephemeral" "Use parameterized SQL." ]
  in
  check "llm system update"
    (update.role = "system"
    && update.content
       = [
           j
             {|{"type":"text","text":"Use parameterized SQL.","cache":{"type":"ephemeral"}}|};
         ]);

  (* --- media outcomes --- *)
  let document part finish =
    Json.Object
      [
        ( "candidates",
          Json.Array
            [
              Json.Object
                ([
                   ( "content",
                     Json.Object
                       [
                         ( "parts",
                           Json.Array
                             (match part with Some p -> [ p ] | None -> []) );
                       ] );
                 ]
                @ (match finish with
                   | Some finish -> [ ("finishReason", Json.String finish) ]
                   | None -> []));
            ] );
      ]
  in
  let spoken =
    j {|{"inlineData":{"mimeType":"audio/L16;codec=pcm;rate=24000","data":"AQI="}}|}
  in
  let heard = j {|{"audioTranscription":{"text":"Hello"}}|} in
  let outcome modality body =
    match M.google_media_outcome ~modality body with
    | Ok () -> ("ok", None)
    | Error outcome -> (outcome.reason, outcome.partial)
  in
  check "media speech incomplete"
    (outcome "speech" (document (Some spoken) None) = ("Provider", None));
  check "media speech max tokens"
    (outcome "speech" (document (Some spoken) (Some "MAX_TOKENS"))
    = ("Incomplete", Some ""));
  check "media speech safety"
    (outcome "speech" (document (Some spoken) (Some "SAFETY"))
    = ("ContentFilter", None));
  check "media speech safety empty"
    (outcome "speech" (document None (Some "SAFETY"))
    = ("ContentFilter", None));
  check "media transcription incomplete"
    (outcome "transcription" (document (Some heard) None)
    = ("Provider", None));
  check "media transcription max tokens"
    (outcome "transcription" (document (Some heard) (Some "MAX_TOKENS"))
    = ("Incomplete", Some "Hello"));
  check "media transcription prohibited"
    (outcome "transcription"
       (document (Some heard) (Some "PROHIBITED_CONTENT"))
    = ("ContentFilter", None));
  check "media transcription safety empty"
    (outcome "transcription" (document None (Some "SAFETY"))
    = ("ContentFilter", None));
  List.iter
    (fun _name ->
      match M.collect_media_response [] with
      | Error error ->
          check "media collect incomplete"
            (error.reason = "Provider"
            && error.problem = "incomplete-stream" && error.retryable)
      | Ok _ -> failwith "FAIL: media collect")
    [ "image"; "speech"; "transcription" ];

  (* --- api-media --- *)
  check "api embedding split"
    (T.embedding_chunks
       ~max_values:(Some (fun _ -> Some 2))
       ~model_id:"test-model" [ "one"; "two"; "three" ]
    = [ [ "one"; "two" ]; [ "three" ] ]);
  let pick id = if id = "one-at-a-time" then Some 1 else None in
  check "api embedding by id"
    (List.length
       (T.embedding_chunks ~max_values:(Some pick) ~model_id:"one-at-a-time"
          [ "one"; "two"; "three" ])
     = 3
    && List.length
         (T.embedding_chunks ~max_values:(Some pick) ~model_id:"batched"
            [ "one"; "two"; "three" ])
       = 1);
  let api =
    T.api_with
      {
        T.empty_api with
        headers = [ ("Cartesia-Version", "api"); ("x-pin", "api") ];
      }
      ~base_url:(fun () -> "https://media.test/v1")
      ~query:[ ("v", [ "2" ]) ] ~headers:[ ("x-pin", "host") ] ()
  in
  (match
     T.resolve_api api ~path:"/tts" ~headers:[ ("x-model", "1") ] ()
   with
   | Ok url, headers ->
       check "api query" (url = "https://media.test/v1/tts?v=2");
       check "api headers"
         (T.header headers "cartesia-version" = Some "api"
         && T.header headers "x-pin" = Some "host"
         && T.header headers "x-model" = Some "1")
   | Error e, _ -> failwith e);
  let api =
    T.api_with
      { T.empty_api with headers = [ ("x-version", "1"); ("x-pin", "api") ] }
      ~base_url:(fun () -> "https://media.test/v1")
      ~query:[ ("v", [ "2" ]) ] ~headers:[ ("x-pin", "host") ] ()
  in
  (match T.resolve_api api ~path:"/decisions" () with
   | Ok url, headers ->
       check "api decision url" (url = "https://media.test/v1/decisions?v=2");
       check "api decision headers"
         (T.header headers "x-version" = Some "1"
         && T.header headers "x-pin" = Some "host")
   | Error e, _ -> failwith e);
  let api =
    T.api_with T.empty_api ~base_url:(fun () -> "https://media.test/v1")
      ~query:[ ("api-version", [ "2025-01-01" ]) ] ()
  in
  let api = T.api_with api ~query:[ ("trace", [ "1" ]) ] () in
  let api = T.api_with api ~headers:[ ("x-extra", "1") ] () in
  (match T.resolve_api api ~path:"/embeddings" () with
   | Ok url, headers ->
       check "api chained query"
         (url
         = "https://media.test/v1/embeddings?api-version=2025-01-01&trace=1");
       check "api chained headers" (T.header headers "x-extra" = Some "1")
   | Error e, _ -> failwith e);
  let base = ref "https://media.test/v1" in
  let api = T.api_with T.empty_api ~base_url:(fun () -> !base) () in
  base := "https://media.test/v2";
  (match T.resolve_api api ~path:"/embeddings" () with
   | Ok url, _ -> check "api effect base" (url = "https://media.test/v2/embeddings")
   | Error e, _ -> failwith e);

  (* --- compaction-http shape --- *)
  let checkpoint =
    j {|{"type":"compaction","id":"cmp_local","encrypted_content":"opaque-local-state"}|}
  in
  let compact_body =
    Json.Object
      [
        ("object", Json.String "response.compaction");
        ("output", Json.Array [ checkpoint ]);
        ( "usage",
          j {|{"input_tokens":100,"output_tokens":10,"total_tokens":110}|} );
      ]
  in
  check "compaction checkpoint"
    (M.compaction_checkpoint compact_body = Some checkpoint);
  check "compaction replay first"
    (List.hd (M.replay_input ~checkpoint [ Json.String "next" ]) = checkpoint);
  eq "compaction tool output"
    (M.tool_result_item ~id:"call_1" ~output:"42")
    (j {|{"type":"function_call_output","call_id":"call_1","output":"42"}|});

  (* --- stream-sequence chunk equivalence --- *)
  let sse =
    "data: {\"type\":\"response.output_text.delta\",\"delta\":\"The answer is 42.\"}\n\n"
    ^ "data: {\"type\":\"response.completed\"}\n\n" ^ "data: [DONE]\n\n"
  in
  let whole = M.sse_payloads_of_chunks [ sse ] in
  check "stream whole nonempty" (whole <> []);
  List.iter
    (fun size ->
      check
        (Printf.sprintf "stream chunk %d" size)
        (M.sse_payloads_of_chunks (M.chunk_bytes sse size) = whole))
    [ 1; 7; 32; 256 ];

  (* --- runner wiring --- *)
  check "async enabled gpt6 responses"
    (Ai_async_tools.async_enabled_for ~protocol_async_tools:true
       ~provider:"openai" ~model_id:"gpt-6-luna" ~settings:None);
  check "async disabled anthropic protocol"
    (not
       (Ai_async_tools.async_enabled_for ~protocol_async_tools:false
          ~provider:"anthropic" ~model_id:"claude-haiku-5-5" ~settings:None));
  check "async settings override off"
    (not
       (Ai_async_tools.async_enabled_for ~protocol_async_tools:true
          ~provider:"openai" ~model_id:"gpt-6-luna"
          ~settings:
            (Some (j {|{"compatibility":{"supportsAsyncTools":false}}|}))));
  eq "async mark body"
    (Ai_async_tools.mark_responses_body ~async_names:[ "lookup" ]
       ~running_ids:[ "call_1" ]
       (j
          {|{"tools":[{"type":"function","name":"lookup"}],"input":[{"type":"function_call","call_id":"call_1","name":"lookup","arguments":"{}"}]}|}))
    (j
       {|{"tools":[{"type":"function","name":"lookup","async":true}],"input":[{"type":"function_call","call_id":"call_1","name":"lookup","arguments":"{}","async":true}]}|});
  check "job xai unknown invalid"
    (match
       Ai_job_outcomes.xai_video_status (j {|{"status":"warming_up"}|})
     with
     | Ai_job_outcomes.Invalid_output _ -> true
     | _ -> false);
  print_endline "test_ut_ai15 ok"
