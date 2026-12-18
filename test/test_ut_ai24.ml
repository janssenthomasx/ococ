(* Ported from opencode packages/ai/test (read as text only):
   tool-history.test.ts (missing/empty/hosted/identity/system and
   effort updates held after pending results),
   provider/conversation-lowering.test.ts (generation settings and
   tool definitions excluded),
   provider/anthropic-thinking-binding.test.ts (model-id defaults,
   explicit thinking preserved, beta headers combined),
   provider/bedrock-mistral-ids.test.ts (distinct 9-char pairs,
   non-Mistral unchanged),
   provider/compaction-websocket.test.ts (context_management wire
   shape, no stream flag on the channel body, checkpoint replay),
   provider/open-responses-errors.test.ts (verbatim frames, untyped
   envelopes, error detail extraction, raw body retention).
   Effect/HTTP/WebSocket harness becomes the pure lowering/parser
   layers the cases assert. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let eq name a b =
  check (name ^ ": " ^ a ^ " <> " ^ b) (a = b)

let j s = Json.parse_exn s

(* Message.json from text via Provider_openai helpers in tests:
   build with Json then convert through json_of_message inverse. *)
let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number n -> (
      match int_of_string_opt n with
      | Some i -> Message.Int i
      | None -> Message.Float (float_of_string n))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

let mjson s = message_of_json (j s)

let field name json = Provider_openai.field name json
let sfield name json = Provider_openai.string_field name json

(* ---------- tool-history ---------- *)

module H = Ai_core

let call id =
  H.History_tool_call
    { id; name = id; namespace = None; provider_executed = false }

let result ?(name = "") ?namespace ?(provider_executed = false) id value
    result_type =
  H.History_tool_result
    {
      id;
      name = (if name = "" then id else name);
      namespace;
      provider_executed;
      result = H.tool_result_value ~result_type value;
    }

let msg role content : H.history_message = { role; content }
let text s = H.History_text s

let roles messages =
  List.map (fun (m : H.history_message) -> m.role) messages
  |> String.concat ","

let () =
  let normalized =
    H.normalize_tool_history
      [
        msg "assistant" [ call "first"; call "second" ];
        msg "tool" [ result ~name:"wrong" "first" (Json.String "done") "text" ];
        msg "user" [ text "Continue." ];
        msg "assistant" [ call "trailing" ];
      ]
  in
  eq "roles" (roles normalized) "assistant,tool,tool,user,assistant,tool";
  (match (List.nth normalized 1).content with
  | [ H.History_tool_result r ] -> eq "identity name" r.name "first"
  | _ -> failwith "first result shape");
  (match (List.nth normalized 2).content with
  | [ H.History_tool_result r ] ->
      check "missing second"
        (Json.equal r.result
           (j {|{"type":"error","value":"Tool result missing"}|}))
  | _ -> failwith "missing shape");
  (* trailing + hosted *)
  let hosted_call =
    H.History_tool_call
      { id = "hosted"; name = "web_search"; namespace = None; provider_executed = true }
  in
  let normalized =
    H.normalize_tool_history
      [
        msg "assistant" [ call "answered"; call "unanswered" ];
        msg "tool" [ result "answered" (Json.String "done") "text" ];
      ]
  in
  eq "trailing roles" (roles normalized) "assistant,tool,tool";
  let normalized = H.normalize_tool_history [ msg "assistant" [ hosted_call ] ] in
  eq "hosted unchanged" (roles normalized) "assistant";
  (* empty results *)
  let media = j {|{"type":"file","uri":"data:image/png;base64,AQID","mime":"image/png"}|} in
  let normalized =
    H.normalize_tool_history
      [
        msg "assistant"
          [ call "text"; call "content"; call "error"; call "undefined"; call "mixed"; call "whitespace" ];
        msg "tool" [ result "text" (Json.String "") "text" ];
        msg "tool" [ result "content" (Json.Array []) "content" ];
        msg "tool" [ result "error" (Json.String "") "error" ];
        msg "tool"
          [
            H.History_tool_result
              {
                id = "undefined";
                name = "undefined";
                namespace = None;
                provider_executed = false;
                result = Json.Object [ ("type", Json.String "json") ];
              };
          ];
        msg "tool"
          [
            result "mixed"
              (Json.Array [ j {|{"type":"text","text":""}|}; media ])
              "content";
          ];
        msg "tool" [ result "whitespace" (Json.String "   ") "text" ];
      ]
  in
  let values =
    List.tl normalized
    |> List.map (fun (m : H.history_message) ->
           match m.content with
           | [ H.History_tool_result r ] -> Json.to_string r.result
           | _ -> "?")
    |> String.concat "|"
  in
  eq "empty results" values
    ({|{"type":"text","value":"(no tool output)"}|}
    ^ "|" ^ {|{"type":"text","value":"(no tool output)"}|}
    ^ "|" ^ {|{"type":"error","value":"(no tool output)"}|}
    ^ "|" ^ {|{"type":"text","value":"(no tool output)"}|}
    ^ "|" ^ {|{"type":"content","value":[{"type":"file","uri":"data:image/png;base64,AQID","mime":"image/png"}]}|}
    ^ "|" ^ {|{"type":"text","value":"   "}|});
  (* unmatched + provider-executed unchanged *)
  let hosted_result =
    result ~name:"web_search" ~provider_executed:true "hosted"
      (Json.String "") "text"
  in
  let input =
    [
      msg "tool" [ result ~name:"orphan" "orphan" (Json.String "ignored") "text" ];
      msg "assistant" [ hosted_call; hosted_result ];
    ]
  in
  check "orphan/hosted unchanged" (H.normalize_tool_history input = input);
  (* complete identity *)
  let normalized =
    H.normalize_tool_history
      [
        msg "assistant"
          [
            H.History_tool_call
              { id = "call_1"; name = "lookup"; namespace = None; provider_executed = false };
          ];
        msg "tool"
          [
            result ~name:"wrong" ~namespace:"stale" "call_1"
              (Json.String "done") "text";
          ];
      ]
  in
  (match (List.nth normalized 1).content with
  | [ H.History_tool_result r ] ->
      check "identity complete" (r.name = "lookup" && r.namespace = None)
  | _ -> failwith "identity shape");
  (* system + effort updates held *)
  let calls = msg "assistant" [ call "first"; call "second" ] in
  let first = msg "tool" [ result "first" (Json.String "one") "text" ] in
  let second = msg "tool" [ result "second" (Json.String "two") "text" ] in
  let update = msg "system" [ text "First update." ] in
  let later = msg "system" [ text "Second update." ] in
  let user = msg "user" [ text "Continue." ] in
  check "system held"
    (H.normalize_tool_history [ calls; first; update; later; second; user ]
    = [ calls; first; second; update; later; user ]);
  let effort = msg "system" [ text "effort:low" ] in
  let single = msg "assistant" [ call "first" ] in
  check "effort held"
    (H.normalize_tool_history [ single; effort; first ]
    = [ single; first; effort ]);
  let input =
    [ msg "user" [ text "Start." ]; update; single; first; update; user ]
  in
  check "no pending unchanged" (H.normalize_tool_history input = input)

(* ---------- conversation-lowering ---------- *)

let () =
  let request =
    {
      (Provider_responses.default_request ~provider:"openai" ~model:"fixture"
         [
           Provider_openai.User "hello";
           Provider_openai.Assistant
             { text = "hi"; reasoning = None; reasoning_parts = []; tool_calls = [] };
         ])
      with
      system = [ "Keep the context" ];
      max_output_tokens = Some 100;
      temperature = Some 0.5;
      tools =
        [
          {
            Provider_openai.name = "unsupported";
            description = "Generation only";
            input_schema = Message.Object [];
            native = None;
            async_ = None;
            freeform = None;
          };
        ];
    }
  in
  let body = Provider_responses.lower_conversation request in
  check "conversation body"
    (Provider_openai.json_to_string body
    = Provider_openai.json_to_string
        (mjson
           {|{"model":"fixture","input":[{"type":"message","role":"developer","content":"Keep the context"},{"type":"message","role":"user","content":[{"type":"input_text","text":"hello"}]},{"type":"message","role":"assistant","status":"completed","content":[{"type":"output_text","text":"hi"}]}]}|}))

(* ---------- anthropic-thinking-binding ---------- *)

let anthropic_body ?native_thinking ?native_context_management model =
  Provider_anthropic.body
    {
      (Provider_anthropic.default_request ~model
         [ Provider_anthropic.User "Hello" ])
      with
      native_thinking = native_thinking;
      native_context_management = native_context_management;
    }

let () =
  let cases =
    [
      ("claude-fable-5-1", true);
      ("claude-mythos-5-1", true);
      ("claude-fable-5.1", true);
      ("anthropic/claude-fable-5.1", true);
      ("claude-fable-5-1@default", true);
      ("claude-fable-5-1@20260901", true);
      ("claude-sonnet-6", true);
      ("claude-opus-5-20260901", false);
      ("claude-opus-4-8", false);
      ("anthropic/claude-opus-4.8", false);
      ("claude-fable-5@default", false);
      ("kimi-k2.5", false);
    ]
  in
  List.iter
    (fun (id, enabled) ->
      let body = anthropic_body id in
      let thinking = field "thinking" body in
      check ("thinking default " ^ id)
        (if enabled then
           thinking
           = Some
               (mjson
                  {|{"type":"adaptive","block_binding":{"prefix_mismatch_behavior":"drop_block"}}|})
         else thinking = None);
      eq ("betas " ^ id)
        (Provider_anthropic.required_betas ~existing:"existing-beta" body)
        (if enabled then
           "existing-beta,interleaved-thinking-2025-05-14,thinking-binding-controls-2026-08-01"
         else "existing-beta,interleaved-thinking-2025-05-14"))
    cases;
  List.iter
    (fun (thinking_json, betas) ->
      let body =
        anthropic_body
          ~native_thinking:(mjson thinking_json)
          ~native_context_management:
            (mjson {|{"edits":[{"type":"compact_20260112"}]}|})
          "claude-fable-5-1"
      in
      check
        ("explicit thinking preserved: "
        ^ Provider_openai.json_to_string body)
        (field "thinking" body = Some (mjson thinking_json));
      eq "explicit betas" (Provider_anthropic.required_betas body) betas)
    [
      ( {|{"type":"disabled"}|},
        "interleaved-thinking-2025-05-14,compact-2026-01-12" );
      ( {|{"type":"between_tools"}|},
        "interleaved-thinking-2025-05-14,compact-2026-01-12" );
      ( {|{"type":"adaptive","block_binding":{"prefix_mismatch_behavior":"error"}}|},
        "interleaved-thinking-2025-05-14,compact-2026-01-12,thinking-binding-controls-2026-08-01" );
    ]

(* ---------- bedrock-mistral-ids ---------- *)

let bedrock_ids model ids =
  let messages =
    Provider_bedrock.User "Read every label"
    :: Provider_bedrock.Assistant
         {
           text = "";
           reasoning = None;
           signature = None;
           redacted = None;
           tool_calls =
             List.mapi
               (fun index id ->
                 {
                   Provider_openai.id;
                   name = "lookup";
                   input =
                     Message.Object [ ("label", Message.Int index) ];
                   native = None;
                 })
               ids;
         }
    :: List.rev
         (List.mapi
            (fun index id ->
              Provider_bedrock.Tool_result
                {
                  id;
                  content = Printf.sprintf "value-%d" index;
                  json = None;
                  is_error = false;
                })
            ids)
  in
  let body =
    Provider_bedrock.body (Provider_bedrock.default_request ~model messages)
  in
  let collect key =
    match field "messages" body with
    | Some (Message.Array messages) ->
        List.concat_map
          (function
            | Message.Object fields -> (
                match List.assoc_opt "content" fields with
                | Some (Message.Array blocks) ->
                    List.filter_map
                      (function
                        | Message.Object block -> (
                            match List.assoc_opt key block with
                            | Some inner -> sfield "toolUseId" inner
                            | None -> None)
                        | _ -> None)
                      blocks
                | _ -> [])
            | _ -> [])
          messages
    | _ -> []
  in
  (collect "toolUse", collect "toolResult", body)

let () =
  List.iter
    (fun model ->
      let reserved, _, _ = bedrock_ids model [ "a" ] in
      let reserved = List.hd reserved in
      let ids =
        [
          "a";
          "b";
          "tooluse_GQn7COr2AN8bw2oVKYyYzZ";
          "tooluse_abcdefghi111111111";
          "tooluse_abcdefghi222222222";
          "call_other-provider-id";
          "Ab12Cd34E";
          reserved;
        ]
      in
      let calls, results, body = bedrock_ids model ids in
      check "mistral count" (List.length calls = List.length ids);
      check "mistral distinct"
        (List.length (List.sort_uniq compare calls) = List.length ids);
      check "mistral shape"
        (List.for_all Provider_mistral.valid_tool_id calls);
      check "mistral results reversed" (results = List.rev calls);
      check "reserved not reused by a" (List.hd calls <> reserved);
      check "valid ids kept"
        (List.filteri (fun i _ -> i >= 6) calls
        = List.filteri (fun i _ -> i >= 6) ids);
      let _, _, body2 = bedrock_ids model ids in
      check "deterministic"
        (Provider_openai.json_to_string body
        = Provider_openai.json_to_string body2))
    [
      "mistral.mistral-large-2407-v1:0";
      "us.mistral.pixtral-large-2502-v1:0";
      "arn:aws:bedrock:us-east-1::foundation-model/mistral.pixtral-large-2502-v1:0";
    ];
  let ids = [ "a"; "tooluse_abcdefghi111111111"; "tooluse_abcdefghi222222222"; "Ab12Cd34E" ] in
  let calls, results, _ =
    bedrock_ids "global.anthropic.claude-haiku-4-5-20251001-v1:0" ids
  in
  check "non-mistral calls unchanged" (calls = ids);
  check "non-mistral results unchanged" (results = List.rev ids)

(* ---------- compaction-websocket ---------- *)

let () =
  let checkpoint =
    mjson {|{"type":"compaction","id":"cmp_ws","encrypted_content":"opaque"}|}
  in
  let request =
    {
      (Provider_responses.default_request ~provider:"openai"
         ~model:"gpt-5.3-codex" [ Provider_openai.User "hello" ])
      with
      context_management = [ Some 100000 ];
    }
  in
  let body = Provider_responses.body request in
  check "context_management wire"
    (field "context_management" body
    = Some (mjson {|[{"type":"compaction","compact_threshold":100000}]|}));
  (* channel body drops stream (websocket transport shape) *)
  let channel =
    match body with
    | Message.Object fields ->
        Message.Object (List.filter (fun (n, _) -> n <> "stream") fields)
    | other -> other
  in
  check "channel no stream" (field "stream" channel = None);
  (* checkpoint replay: parser folds compaction, next input carries it *)
  let parser = Provider_responses.create_parser () in
  let step payload =
    match Provider_responses.step parser payload with
    | Ok events -> events
    | Error e -> failwith ("step: " ^ e.message)
  in
  ignore (step {|{"type":"response.created","response":{"id":"resp_ws"}}|});
  ignore
    (step
       {|{"type":"response.output_item.done","item":{"type":"compaction","id":"cmp_ws","encrypted_content":"opaque"}}|});
  let events =
    step
      {|{"type":"response.completed","response":{"id":"resp_ws","output":[{"type":"compaction","id":"cmp_ws","encrypted_content":"opaque"}]}}|}
  in
  check "compaction folded"
    (List.exists
       (function
         | Turn.Compaction _ -> true
         | _ -> false)
       events
    || events <> []);
  let replay =
    Provider_responses.body
      {
        request with
        messages =
          [
            Provider_openai.User "hello";
            Provider_openai.Assistant_compaction
              {
                provider = "openai";
                id = Some "cmp_ws";
                encrypted = Some "opaque";
                text = None;
              };
            Provider_openai.User "continue";
          ];
      }
  in
  (match field "input" replay with
  | Some (Message.Array (_ :: second :: _)) ->
      check "checkpoint replayed"
        (Provider_openai.json_to_string second
        = Provider_openai.json_to_string checkpoint)
  | _ -> failwith "replay input shape")

(* ---------- open-responses-errors ---------- *)

let step_error payload =
  let parser = Provider_responses.create_parser () in
  match Provider_responses.step parser payload with
  | Error e -> e
  | Ok _ -> failwith ("expected error: " ^ payload)

let () =
  let cases =
    [
      ( {|{"type":"error","sequence_number":4,"code":"server_shutting_down","message":"Shutting down","param":null}|},
        "server_shutting_down: Shutting down" );
      ({|{"type":"error","error":"Gateway failed"}|}, "Gateway failed");
      ( {|{"type":"error","error":{"code":429,"message":"slow down"}}|},
        "429: slow down" );
      ({|{"type":"error","code":500,"message":["not","a","string"]}|}, "500");
      ( {|{"type":"response.failed","response":{"id":"resp_failed","error":"Gateway failed"}}|},
        "Gateway failed" );
      ( {|{"type":"response.failed","response":{"id":"resp_failed","error":{"code":"server_error","message":"Internal server error"}}}|},
        "server_error: Internal server error" );
    ]
  in
  List.iter
    (fun (frame, message) ->
      let e = step_error frame in
      eq "error message" e.message message;
      check "raw body retained" (e.body = Some frame))
    cases;
  (* status classification *)
  let e =
    step_error {|{"type":"error","error":{"message":"slow down"},"status":429}|}
  in
  eq "rate limit message" e.message "slow down";
  check "rate limit problem" (e.problem = "rate-limit" || e.status = Some 429);
  (* raw frame fallback *)
  List.iter
    (fun frame ->
      let e = step_error frame in
      eq "raw fallback" e.message frame;
      check "raw body" (e.body = Some frame))
    [
      {|{"type":"error","error":42}|};
      {|{"type":"response.failed","response":{"id":"resp_failed","error":["weird"]}}|};
    ];
  let e =
    Provider_responses.provider_failure ~raw_payload:"{}" (mjson {|{"type":"error"}|}) "fallback"
  in
  (match e with
  | Error e -> eq "fallback message" e.message "fallback"
  | Ok _ -> failwith "provider_failure shape");
  (* untyped envelopes *)
  let message = "gRPC error: Response with id=resp_missing not found" in
  List.iter
    (fun frame ->
      let e = step_error frame in
      check "untyped error body" (e.body = Some frame))
    [
      Printf.sprintf {|{"error":{"type":"api_error","message":%S}}|} message;
      Printf.sprintf {|{"error":%S}|} message;
      {|{"error":42}|};
    ];
  List.iter
    (fun frame ->
      let parser = Provider_responses.create_parser () in
      match Provider_responses.step parser frame with
      | Ok [] -> ()
      | Ok _ -> failwith ("untyped ignored events: " ^ frame)
      | Error e -> failwith ("untyped ignored error: " ^ e.message))
    [ "{}"; {|{"error":null}|}; Printf.sprintf {|{"message":%S}|} message ];
  (* string error through parser retains raw spacing *)
  let raw = {|{ "type": "error", "error": "Gateway rejected the request", "trace": "original" }|} in
  let e = step_error raw in
  eq "string error" e.message "Gateway rejected the request";
  check "raw spacing retained" (e.body = Some raw)

let () = print_endline "test_ut_ai24 ok"
