(* Ported from opencode packages/ai/test (read as text only):
   request-encoding.test.ts, raw-events.test.ts, compaction.test.ts.
   Effect/HTTP harness cases are adapted to the pure decision or
   parser they assert. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s

(* request-encoding.test.ts: compresses the JSON body with the
   requested encoding; plain JSON when unset or none. The media /
   decision / embedding route case shares the same compress step. *)
let () =
  let module E = Ai_core.Request_encoding in
  let body = {|{"model":"gpt-4.1-mini"}|} in
  (match E.compress body (Some E.Zstd) with
   | Some (E.Zstd, compressed) ->
       check "zstd roundtrip" (E.decompress E.Zstd compressed = Some body)
   | _ -> check "zstd compresses" false);
  (match E.compress body (Some E.Gzip) with
   | Some (E.Gzip, compressed) ->
       check "gzip roundtrip" (E.decompress E.Gzip compressed = Some body)
   | _ -> check "gzip compresses" false);
  check "unset is plain" (E.compress body None = None);
  check "none is plain" (E.compress body (Some E.None_encoding) = None);
  check "encoding literals"
    (E.of_string "zstd" = Some E.Zstd
    && E.of_string "gzip" = Some E.Gzip
    && E.of_string "none" = Some E.None_encoding
    && E.of_string "br" = None);
  let headers, sent = E.headers body in
  check "plain headers"
    (headers = [ ("content-type", "application/json") ] && sent = body);
  let headers, sent = E.headers ~encoding:E.None_encoding body in
  check "none headers"
    (headers = [ ("content-type", "application/json") ] && sent = body);
  let headers, sent = E.headers ~encoding:E.Gzip body in
  check "gzip headers"
    (List.assoc_opt "content-encoding" headers = Some "gzip"
    && List.assoc_opt "content-type" headers = Some "application/json"
    && E.decompress E.Gzip sent = Some body);
  (* transport request carries the encoding option *)
  let request =
    Provider_transport.make_request ~url:"https://api.openai.test/v1/chat"
      ~body ~encoding:E.Gzip ()
  in
  check "transport encoding" (request.encoding = Some E.Gzip)

(* raw-events.test.ts: stream emits every frame before its own
   events only when requested; generate ignores raw events. *)
let () =
  let frames =
    [
      {|{"type":"message_start","message":{"usage":{"input_tokens":5}}}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}|};
      {|{"type":"future_event","detail":"unknown to the protocol"}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"Hello"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":1}}|};
      {|{"type":"message_stop"}|};
      {|{"type":"ping"}|};
    ]
  in
  let body =
    frames
    |> List.map (fun frame ->
           let type_ =
             match Json.find "type" (j frame) with
             | Some (Json.String t) -> t
             | _ -> ""
           in
           "event: " ^ type_ ^ "\ndata: " ^ frame ^ "\n\n")
    |> String.concat ""
  in
  let raw =
    match Provider_anthropic.parse_sse ~include_raw:true body with
    | Ok events -> events
    | Error e -> failwith ("raw parse: " ^ e.message)
  in
  let plain =
    match Provider_anthropic.parse_sse body with
    | Ok events -> events
    | Error e -> failwith ("plain parse: " ^ e.message)
  in
  let raw_frames =
    List.filter_map
      (function Turn.Raw data -> Some data | _ -> None)
      raw
  in
  check "raw frames verbatim"
    (raw_frames = List.filter_map Stream.Json.parse_opt frames);
  let sequence =
    List.map
      (function
        | Turn.Raw data -> (
            match data with
            | Message.Object fields -> (
                match List.assoc_opt "type" fields with
                | Some (Message.String t) -> "raw:" ^ t
                | _ -> "raw:?")
            | _ -> "raw:?")
        | event -> Turn.event_type event)
      raw
  in
  check "raw interleaving"
    (sequence
    = [
        "raw:message_start";
        "raw:content_block_start";
        "text-start";
        "raw:future_event";
        "raw:content_block_delta";
        "text-delta";
        "raw:content_block_stop";
        "text-end";
        "raw:message_delta";
        "raw:message_stop";
        "finish";
        "raw:ping";
      ]);
  check "non-raw equals plain"
    (List.filter (function Turn.Raw _ -> false | _ -> true) raw = plain);
  check "plain has no raw"
    (not (List.exists (function Turn.Raw _ -> true | _ -> false) plain));
  (* generate ignores raw: both folds complete to the same text *)
  let fold_text events =
    match Ai_core.fold_complete (List.fold_left Ai_core.fold_reduce (Ai_core.fold_empty ()) events) with
    | Some response -> response.text
    | None -> failwith "fold incomplete"
  in
  check "generate ignores raw" (fold_text raw = "Hello" && fold_text plain = "Hello")

(* compaction.test.ts *)
let () =
  let module C = Ai_core.Compaction in
  (* runtime capability checks follow model and route updates *)
  check "canCompact endpoint default" (C.can_compact C.responses_api);
  check "canCompact trigger" (C.can_compact ~mechanism:"trigger" C.responses_api);
  check "canCompact unsupported" (not (C.can_compact C.no_compact_api));
  check "canCompact xai endpoint" (C.can_compact C.xai_responses_api);
  check "canCompact xai trigger"
    (not (C.can_compact ~mechanism:"trigger" C.xai_responses_api));
  check "canCompact unknown mechanism"
    (not (C.can_compact ~mechanism:"bogus" C.responses_api));
  (* explicit compaction serializes a replacement window without a
     messages alias *)
  let replacement =
    [
      Message.Object
        [ ("role", Message.String "user"); ("content", Message.String "retained input") ];
      Message.Object
        [
          ("role", Message.String "assistant");
          ( "content",
            Message.Array
              [
                C.part_to_json
                  (C.make ~provider:"openai" (Turn.Encrypted "checkpoint"));
              ] );
        ];
    ]
  in
  let encoded = C.response_to_json ~replacement () in
  (match C.response_of_json encoded with
   | Some (decoded, None) -> check "replacement roundtrip" (decoded = replacement)
   | _ -> check "replacement roundtrip" false);
  (match encoded with
   | Message.Object fields ->
       check "no messages alias" (List.assoc_opt "messages" fields = None)
   | _ -> check "no messages alias" false);
  (* compaction survives event assembly without becoming text *)
  let part =
    Turn.Compaction
      {
        provider = "openai";
        id = Some "cmp_1";
        representation = Turn.Encrypted "opaque";
      }
  in
  let events =
    [
      Turn.Text_start { id = "before"; native = None };
      Turn.Text_delta { id = "before"; text = "Before"; native = None };
      Turn.Text_end { id = "before"; text = None; native = None };
      part;
      Turn.Text_start { id = "after"; native = None };
      Turn.Text_delta { id = "after"; text = "After"; native = None };
      Turn.Text_end { id = "after"; text = None; native = None };
      Turn.Finish
        {
          finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
          usage = None;
          native = None;
        };
    ]
  in
  let state = List.fold_left Ai_core.fold_reduce (Ai_core.fold_empty ()) events in
  (match Ai_core.fold_complete state with
   | Some response ->
       let kinds =
         List.map
           (function
             | Ai_core.Fold_text _ -> "text"
             | Ai_core.Fold_reasoning _ -> "reasoning"
             | Ai_core.Fold_tool_call _ -> "tool-call"
             | Ai_core.Fold_tool_result _ -> "tool-result"
             | Ai_core.Fold_compaction _ -> "compaction")
           response.content
       in
       check "content kinds" (kinds = [ "text"; "compaction"; "text" ]);
       check "text excludes compaction" (response.text = "BeforeAfter");
       check "reasoning empty" (response.reasoning = "");
       check "compaction event retained"
         (List.filter
            (function Turn.Compaction _ -> true | _ -> false)
            response.events
         = [ part ])
   | None -> check "fold completes" false);
  (* compaction requires exactly one typed representation *)
  let null_summary = C.make ~provider:"anthropic" (Turn.Summary None) in
  check "null summary part"
    (C.part_to_json null_summary
    = Message.Object
        [
          ("type", Message.String "compaction");
          ("provider", Message.String "anthropic");
          ("text", Message.Null);
        ]);
  check "missing representation rejected"
    (C.part_of_json
       (Message.Object
          [
            ("type", Message.String "compaction");
            ("provider", Message.String "anthropic");
          ])
    = None);
  check "both representations rejected"
    (C.part_of_json
       (Message.Object
          [
            ("type", Message.String "compaction");
            ("provider", Message.String "anthropic");
            ("text", Message.String "summary");
            ("encrypted", Message.String "opaque");
          ])
    = None);
  (* tagged guards accept both checkpoint representations *)
  List.iter
    (fun part ->
      let json = C.part_to_json part in
      check "guard accepts" (C.is_compaction json);
      check "part roundtrip" (C.part_of_json json = Some part))
    [
      C.make ~provider:"openai" (Turn.Encrypted "opaque");
      C.make ~provider:"anthropic" (Turn.Summary (Some "summary"));
      C.make ~provider:"anthropic" (Turn.Summary None);
    ];
  (* explicit compaction on a route without a compact endpoint
     fails with UnsupportedOperation *)
  (match C.unsupported_compaction ~provider:"anthropic" ~route:"messages" () with
   | Ok error ->
       check "unsupported tag" (error.tag = "Unsupported");
       check "unsupported operation" (error.operation = "compact");
       check "unsupported provider" (error.provider = "anthropic");
       check "unsupported route" (error.route = "messages");
       check "unsupported message"
         (error.message
         = "anthropic/messages does not support explicit compaction")
   | Error _ -> check "unsupported shape" false);
  (* anthropic compaction block assembles a summary part *)
  let body =
    String.concat ""
      [
        "event: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"compaction\",\"content\":null}}\n\n";
        "event: content_block_delta\ndata: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"compaction_delta\",\"content\":\"summary text\"}}\n\n";
        "event: content_block_stop\ndata: {\"type\":\"content_block_stop\",\"index\":0}\n\n";
        "event: message_delta\ndata: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":1}}\n\n";
        "event: message_stop\ndata: {\"type\":\"message_stop\"}\n\n";
      ]
  in
  (match Provider_anthropic.parse_sse body with
   | Ok events ->
       check "anthropic compaction event"
         (List.exists
            (function
              | Turn.Compaction
                  {
                    provider = "anthropic";
                    representation = Turn.Summary (Some "summary text");
                    _;
                  } ->
                  true
              | _ -> false)
            events)
   | Error e -> check ("anthropic compaction parse: " ^ e.message) false);
  (* responses compaction item emits once, deduped by id *)
  let parser = Provider_responses.create_parser ~metadata_key:"openai" () in
  let payload =
    {|{"type":"response.output_item.done","output_index":0,"item":{"type":"compaction","id":"cmp_1","encrypted_content":"opaque"}}|}
  in
  (match
     ( Provider_responses.step parser payload,
       Provider_responses.step parser payload )
   with
   | Ok first, Ok second ->
       check "responses compaction emitted"
         (first
         = [
             Turn.Compaction
               {
                 provider = "openai";
                 id = Some "cmp_1";
                 representation = Turn.Encrypted "opaque";
               };
           ]);
       check "responses compaction deduped" (second = [])
   | _ -> check "responses compaction step" false)

let () = print_endline "test_ut_ai4 ok"
