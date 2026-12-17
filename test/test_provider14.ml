(* Batch27 provider14: thinking capability override
   (capabilities.reasoning.blockBinding via config compatibility
   supportsThinkingBlockBinding, Anthropic + Bedrock) and Responses
   WebSocket channel (compaction options preserved, checkpoint
   replay, continuation delta, rejected retry-full). *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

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

let _mjson s = message_of_json (Json.parse_exn s)
let field name json = Provider_openai.field name json

let anthropic_body ?capability model =
  Provider_anthropic.body
    {
      (Provider_anthropic.default_request ~model
         [ Provider_anthropic.User "hi" ])
      with
      block_binding_capability = capability;
    }

let thinking_of body = field "thinking" body

let () =
  (* capability true forces binding on an old model *)
  let body = anthropic_body ~capability:true "claude-sonnet-4-5" in
  check "capability true binding"
    (match thinking_of body with
     | Some thinking -> field "block_binding" thinking <> None
     | None -> false);
  (* capability false suppresses binding on a new model *)
  let body = anthropic_body ~capability:false "claude-opus-5-1" in
  check "capability false no binding"
    (match thinking_of body with
     | Some thinking -> field "block_binding" thinking = None
     | None -> true);
  (* unset keeps model-id detection *)
  let body = anthropic_body "claude-opus-5-1" in
  check "unset new model binding"
    (match thinking_of body with
     | Some thinking -> field "block_binding" thinking <> None
     | None -> false);
  let body = anthropic_body "claude-sonnet-4-5" in
  check "unset old model no binding" (thinking_of body = None);
  (* supports helper directly (ARN-style ids: capability decides) *)
  check "arn capability true"
    (Provider_anthropic.supports_thinking_block_binding ~capability:true
       "arn:aws:bedrock:us-east-1:123:inference-profile/abc");
  check "arn unset false"
    (not
       (Provider_anthropic.supports_thinking_block_binding
          "arn:aws:bedrock:us-east-1:123:inference-profile/abc"))

(* ---------- Bedrock binding ---------- *)

let bedrock_body ?capability ?body_thinking_type model =
  Provider_bedrock.body
    {
      (Provider_bedrock.default_request ~model
         [ Provider_bedrock.User "hi" ])
      with
      options =
        {
          Provider_bedrock.default_options with
          block_binding_capability = capability;
          body_thinking_type;
        };
    }

let additional body = field "additionalModelRequestFields" body

let () =
  let body =
    bedrock_body ~capability:true
      "arn:aws:bedrock:us-east-1:123:inference-profile/abc"
  in
  (match additional body with
   | Some fields ->
       check "bedrock capability binding"
         (match field "thinking" fields with
          | Some thinking -> field "block_binding" thinking <> None
          | None -> false);
       check "bedrock beta"
         (field "anthropic_beta" fields
          = Some
              (Message.Array
                 [ Message.String "thinking-binding-controls-2026-08-01" ]))
   | None -> check "bedrock additional present" false);
  let body =
    bedrock_body ~capability:false "anthropic.claude-opus-5-1-v1:0"
  in
  check "bedrock capability false"
    (match additional body with
     | Some fields -> field "thinking" fields = None
     | None -> true);
  let body = bedrock_body "anthropic.claude-opus-5-1-v1:0" in
  check "bedrock model-id binding"
    (match additional body with
     | Some fields -> (
         match field "thinking" fields with
         | Some thinking -> field "block_binding" thinking <> None
         | None -> false)
     | None -> false);
  (* http body overlay disabled suppresses the default *)
  let body =
    bedrock_body ~body_thinking_type:"between_tools"
      "anthropic.claude-opus-5-1-v1:0"
  in
  check "bedrock overlay disabled"
    (match additional body with
     | Some fields -> field "thinking" fields = None
     | None -> true)

(* ---------- catalog compatibility extraction ---------- *)

let () =
  let config =
    Json.parse_exn
      {|{"compatibility":{"supportsThinkingBlockBinding":true}}|}
  in
  let model =
    Models_catalog.overlay_model "anthropic" "claude-sonnet-4-5" None config
  in
  check "overlay binding true"
    (model.capabilities.reasoning_block_binding = Some true);
  let json = Models_catalog.model_to_json model in
  (match Models_catalog.model_of_json json with
   | Some roundtrip ->
       check "roundtrip binding"
         (roundtrip.capabilities.reasoning_block_binding = Some true)
   | None -> check "roundtrip parses" false)

(* ---------- Responses WebSocket channel ---------- *)

let () =
  check "ws url"
    (Responses_ws.to_websocket_url "https://api.openai.com/v1/responses"
     = Some "wss://api.openai.com/v1/responses");
  check "ws url http"
    (Responses_ws.to_websocket_url "http://localhost:9/responses"
     = Some "ws://localhost:9/responses");
  check "ws url bad" (Responses_ws.to_websocket_url "ftp://x" = None);
  (* compaction-websocket.test.ts shape *)
  let body =
    {|{"model":"gpt-5.3-codex","input":[{"role":"user","content":"hello"}],"context_management":[{"type":"compaction","compact_threshold":100000}],"stream":true,"background":true}|}
  in
  let channel =
    match Responses_ws.channel_message body with
    | Ok channel -> channel
    | Error message -> failwith message
  in
  check "channel type"
    (Responses_ws.string_field "type" channel = Some "response.create");
  check "channel no stream" (Responses_ws.field "stream" channel = None);
  check "channel no background"
    (Responses_ws.field "background" channel = None);
  check "channel context_management"
    (Responses_ws.field "context_management" channel
     = Some
         (Json.parse_exn
            {|[{"type":"compaction","compact_threshold":100000}]|}));
  check "channel non-object"
    (Responses_ws.channel_message "[1]" = Error "Open Responses WebSocket body must be a JSON object");
  (* observer: created -> output compaction -> completed checkpoint *)
  let checkpoint_item =
    Json.parse_exn
      {|{"type":"compaction","id":"cmp_ws","encrypted_content":"opaque"}|}
  in
  let observer =
    Responses_ws.make_observer ~name:"OpenAI Responses" ~request:channel
      ~mode:Responses_ws.Full
  in
  check "observe created"
    (Responses_ws.observe observer
       {|{"type":"response.created","response":{"id":"resp_ws"}}|}
     = Responses_ws.Frame);
  check "observe output"
    (Responses_ws.observe observer
       (Json.to_string
          (Json.Object
             [
               ("type", Json.String "response.output_item.done");
               ("item", checkpoint_item);
             ]))
     = Responses_ws.Frame);
  let checkpoint =
    match
      Responses_ws.observe observer
        (Json.to_string
           (Json.Object
              [
                ("type", Json.String "response.completed");
                ( "response",
                  Json.Object
                    [
                      ("id", Json.String "resp_ws");
                      ("output", Json.Array [ checkpoint_item ]);
                    ] );
              ]))
    with
    | Responses_ws.Completed (Some checkpoint) -> checkpoint
    | _ -> failwith "FAIL: completed checkpoint"
  in
  check "checkpoint id" (checkpoint.response_id = "resp_ws");
  check "checkpoint output" (checkpoint.output = [ checkpoint_item ]);
  (* next request replays checkpoint in input: incremental delta *)
  let next =
    Json.Object
      [
        ("type", Json.String "response.create");
        ("model", Json.String "gpt-5.3-codex");
        ( "input",
          Json.Array
            [
              Json.parse_exn {|{"role":"user","content":"hello"}|};
              checkpoint_item;
              Json.parse_exn {|{"role":"user","content":"continue"}|};
            ] );
        ( "context_management",
          Json.parse_exn {|[{"type":"compaction","compact_threshold":100000}]|} );
      ]
  in
  let message, mode = Responses_ws.create ~checkpoint next in
  check "incremental mode" (mode = Responses_ws.Incremental);
  check "incremental previous"
    (Responses_ws.string_field "previous_response_id" message
     = Some "resp_ws");
  check "incremental delta"
    (Responses_ws.field "input" message
     = Some (Json.Array [ Json.parse_exn {|{"role":"user","content":"continue"}|} ]));
  (* invariant change forces full *)
  let changed =
    Json.Object
      [
        ("type", Json.String "response.create");
        ("model", Json.String "gpt-5.3-codex");
        ("temperature", Json.Number "0.5");
        ( "input",
          Json.Array
            [
              Json.parse_exn {|{"role":"user","content":"hello"}|};
              checkpoint_item;
              Json.parse_exn {|{"role":"user","content":"continue"}|};
            ] );
      ]
  in
  let _, mode = Responses_ws.create ~checkpoint changed in
  check "invariant full" (mode = Responses_ws.Full);
  (* rejected continuation *)
  let observer =
    Responses_ws.make_observer ~name:"OpenAI Responses" ~request:next
      ~mode:Responses_ws.Incremental
  in
  ignore
    (Responses_ws.observe observer
       {|{"type":"response.created","response":{"id":"resp_2"}}|});
  (match
     Responses_ws.observe observer
       {|{"type":"response.failed","response":{"id":"resp_2","error":{"code":"previous_response_not_found","message":"gone"}}}|}
   with
   | Responses_ws.Rejected (recovery, _) ->
       check "rejected recovery" (recovery = "retry-full")
   | _ -> check "rejected shape" false);
  (* event before created *)
  let observer =
    Responses_ws.make_observer ~name:"OpenAI Responses" ~request:channel
      ~mode:Responses_ws.Full
  in
  (match
     Responses_ws.observe observer
       {|{"type":"response.output_text.delta","delta":"x"}|}
   with
   | Responses_ws.Provider_failure _ -> ()
   | _ -> check "before created fails" false);
  print_endline "test_provider14 ok"
