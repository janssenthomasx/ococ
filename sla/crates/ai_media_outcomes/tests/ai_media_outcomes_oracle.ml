(* Differential oracle for ai_media_outcomes: drives the real
   lib/ai_media_outcomes.ml + lib/json.ml + lib/stream.ml
   (Message stubbed to its json type) over the same cases as
   the SLA harness. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let bool_s b = if b then "true" else "false"
let opt_s = function Some s -> s | None -> "<none>"

let rec canon = function
  | Json.Null -> "null"
  | Json.Bool b -> bool_s b
  | Json.Number raw -> "num:" ^ raw
  | Json.String s -> "str:" ^ s
  | Json.Array items -> "[" ^ String.concat "," (List.map canon items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ ":" ^ canon v) fields)
      ^ "}"

let opt_canon = function Some v -> canon v | None -> "<none>"
let j s = Json.parse_exn s

let google_case label modality body =
  match Ai_media_outcomes.google_media_outcome ~modality (j body) with
  | Ok () -> line label "true||<none>"
  | Error outcome ->
      line label
        (Printf.sprintf "false|%s|%s" outcome.reason (opt_s outcome.partial))

let strs items = String.concat "~" items

let ev_list a b c =
  List.filter (fun s -> s <> "") [ a; b; c ]

let collect_case label modality events =
  match Ai_media_outcomes.collect_response ~modality events with
  | Ok events -> line label (Printf.sprintf "true|%s|||false" (strs events))
  | Error e ->
      line label
        (Printf.sprintf "false||%s|%s|%s" e.reason e.problem
           (bool_s e.retryable))

let payloads_case label body =
  let sizes = [ 1; 2; 3; 7; 1000 ] in
  line label
    (String.concat "#"
       (List.map
          (fun size ->
            strs
              (Ai_media_outcomes.sse_payloads_of_chunks
                 (Ai_media_outcomes.chunk_bytes body size)))
          sizes))

let events_case label body =
  line label
    (String.concat "~"
       (List.map canon (Ai_media_outcomes.sse_events body)))

let evs a b c =
  List.map j (List.filter (fun s -> s <> "") [ a; b; c ])

let image_case label route events =
  match Ai_media_outcomes.collect_image_events ~route_name:route events with
  | Ok collect ->
      line label
        (Printf.sprintf "true|%s|%s|||false"
           (String.concat ","
              (List.map
                 (fun (b64, format) -> b64 ^ ":" ^ format)
                 collect.images))
           (opt_canon collect.usage))
  | Error e ->
      line label
        (Printf.sprintf "false||<none>|%s|%s|%s" e.reason e.problem
           (bool_s e.retryable))

let trans_case label route events =
  match
    Ai_media_outcomes.collect_transcription_events ~route_name:route events
  with
  | Ok collect ->
      let dur =
        match collect.duration with
        | Some f -> Int64.to_string (Int64.bits_of_float f)
        | None -> "<none>"
      in
      line label
        (Printf.sprintf "true|%s|%s|%s|%s|||false" collect.text
           (opt_s collect.language) dur (opt_canon collect.usage))
  | Error e ->
      line label
        (Printf.sprintf "false||<none>|<none>|<none>|%s|%s|%s" e.reason
           e.problem (bool_s e.retryable))

let () =
  google_case "g_stop_speech" "speech"
    "{\"candidates\":[{\"finishReason\":\"STOP\",\"content\":{\"parts\":[{\"inlineData\":{\"data\":\"AA\"}}]}}]}";
  google_case "g_max_transcription" "transcription"
    "{\"candidates\":[{\"finishReason\":\"MAX_TOKENS\",\"content\":{\"parts\":[{\"text\":\"x\"},{\"audioTranscription\":{\"text\":\"partial words\"}}]}}]}";
  google_case "g_max_speech" "speech"
    "{\"candidates\":[{\"finishReason\":\"MAX_TOKENS\",\"content\":{\"parts\":[]}}]}";
  google_case "g_max_trans_none" "transcription"
    "{\"candidates\":[{\"finishReason\":\"MAX_TOKENS\"}]}";
  google_case "g_safety" "speech" "{\"candidates\":[{\"finishReason\":\"SAFETY\"}]}";
  google_case "g_prohibited" "image"
    "{\"candidates\":[{\"finishReason\":\"PROHIBITED_CONTENT\"}]}";
  google_case "g_blocklist" "image"
    "{\"candidates\":[{\"finishReason\":\"BLOCKLIST\"}]}";
  google_case "g_spii" "image" "{\"candidates\":[{\"finishReason\":\"SPII\"}]}";
  google_case "g_unspecified" "speech"
    "{\"candidates\":[{\"finishReason\":\"FINISH_REASON_UNSPECIFIED\"}]}";
  google_case "g_other" "speech" "{\"candidates\":[{\"finishReason\":\"OTHER\"}]}";
  google_case "g_missing" "speech"
    "{\"candidates\":[{\"content\":{\"parts\":[]}}]}";
  google_case "g_no_candidates" "speech" "{}";
  google_case "g_empty_candidates" "speech" "{\"candidates\":[]}";
  google_case "g_finish_number" "speech"
    "{\"candidates\":[{\"finishReason\":3}]}";

  collect_case "c_finish" "image" (ev_list "start" "finish" "");
  collect_case "c_no_finish" "image" (ev_list "start" "delta" "");
  collect_case "c_empty" "speech" (ev_list "" "" "");
  collect_case "c_transcription" "transcription" (ev_list "delta" "" "");

  line "checkpoint_first"
    (opt_canon
       (Ai_media_outcomes.compaction_checkpoint
          (j "{\"output\":[{\"type\":\"compaction\",\"id\":\"c1\"},{\"type\":\"message\"}]}")));
  line "checkpoint_empty"
    (opt_canon (Ai_media_outcomes.compaction_checkpoint (j "{\"output\":[]}")));
  line "checkpoint_none"
    (opt_canon (Ai_media_outcomes.compaction_checkpoint (j "{}")));
  line "replay"
    (canon
       (Json.Array
          (Ai_media_outcomes.replay_input (j "{\"type\":\"compaction\"}")
             [ j "{\"a\":1}"; j "{\"b\":2}" ])));
  line "tool_result"
    (canon (Ai_media_outcomes.tool_result_item ~id:"call_1" ~output:"done"));

  line "chunk_3" (strs (Ai_media_outcomes.chunk_bytes "abcdefg" 3));
  line "chunk_0" (strs (Ai_media_outcomes.chunk_bytes "abc" 0));
  line "chunk_neg" (strs (Ai_media_outcomes.chunk_bytes "abc" (-1)));
  line "chunk_big" (strs (Ai_media_outcomes.chunk_bytes "abc" 10));
  line "chunk_empty" (strs (Ai_media_outcomes.chunk_bytes "" 3));

  payloads_case "sse_done" "data: {\"a\":1}\n\ndata: [DONE]\n\ndata: after\n\n";
  payloads_case "sse_keepalive"
    ": keepalive\n\ndata: x\n\ndata: null\n\ndata: : keepalive\n\n";
  payloads_case "sse_event_name" "event: foo\ndata: y\n\ndata: z\n\n";
  payloads_case "sse_terminal"
    "data: {\"type\":\"response.completed\"}\n\ndata: after\n\n";
  payloads_case "sse_terminal_x"
    "data: {\"type\":\"response.completed\",\"x\":1}\n\ndata: after\n\n";
  payloads_case "sse_interaction_cont"
    "data: {\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}\n\ndata: after\n\n";
  payloads_case "sse_interaction_done"
    "data: {\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"done\"}}\n\ndata: after\n\n";
  payloads_case "sse_multiline" "data: multi\ndata: line\n\n";
  payloads_case "sse_crlf" "data: a\r\n\r\ndata: b\r\n\r\n";
  payloads_case "sse_cr_only" "data: a\r\rdata: b\r\r";
  payloads_case "sse_unterminated" "data: a\ndata: b";
  payloads_case "sse_bom" "\xef\xbb\xbfdata: a\n\n";
  payloads_case "sse_bare_data" "data\ndata: b\n\n";
  payloads_case "sse_error_terminal"
    "data: {\"type\":\"error\"}\n\ndata: after\n\n";
  payloads_case "sse_mention_only"
    "data: {\"type\":\"response.output_text.delta\",\"delta\":\"response.completed\"}\n\ndata: after\n\n";
  payloads_case "sse_malformed_mention"
    "data: {\"type\":\"response.completed\"\n\ndata: after\n\n";
  payloads_case "sse_message_end"
    "data: {\"type\":\"message-end\"}\n\ndata: after\n\n";
  payloads_case "sse_empty" "";
  payloads_case "sse_no_space" "data:x\n\ndata:  y\n\n";
  payloads_case "sse_field_only_event" "event\ndata: q\n\n";

  events_case "ev_jsonc" "data: {\"a\":1, /* c */ \"b\":[1,2,],}\n\n";
  events_case "ev_invalid_filtered" "data: notjson\n\ndata: {\"ok\":true}\n\n";
  events_case "ev_done_excluded"
    "data: {\"a\":1}\n\ndata: [DONE]\n\ndata: {\"b\":2}\n\n";
  events_case "ev_terminal_stop"
    "data: {\"type\":\"response.completed\"}\n\ndata: {\"b\":2}\n\n";
  events_case "ev_dup_keys" "data: {\"a\":1,\"b\":2,\"a\":3}\n\n";
  events_case "ev_string_escapes"
    "data: {\"s\":\"a\\u00e9b\\ud83d\\ude00\"}\n\n";
  events_case "ev_numbers"
    "data: {\"n\":-0.5e+10,\"m\":0,\"k\":123456789012345678901234567890}\n\n";
  events_case "ev_deep"
    ("data: " ^ String.make 600 '[' ^ String.make 600 ']' ^ "\n\n");

  line "is_sse_data" (bool_s (Ai_media_outcomes.is_sse_body "data: x"));
  line "is_sse_event" (bool_s (Ai_media_outcomes.is_sse_body "event: x"));
  line "is_sse_colon" (bool_s (Ai_media_outcomes.is_sse_body ": hi"));
  line "is_sse_mid" (bool_s (Ai_media_outcomes.is_sse_body "x\ndata: y"));
  line "is_sse_plain" (bool_s (Ai_media_outcomes.is_sse_body "plain"));
  line "is_sse_empty" (bool_s (Ai_media_outcomes.is_sse_body ""));
  line "is_sse_nocolon" (bool_s (Ai_media_outcomes.is_sse_body "data"));

  image_case "img_ok" "openai-images"
    (evs
       "{\"type\":\"image_generation.partial_image\",\"partial_image_index\":0}"
       "{\"type\":\"image_generation.completed\",\"b64_json\":\"QUJD\",\"output_format\":\"jpeg\",\"usage\":{\"total_tokens\":5}}"
       "");
  image_case "img_edit_default" "openai-images"
    (evs "{\"type\":\"image_edit.completed\",\"b64_json\":\"REVG\"}" "" "");
  image_case "img_error" "openai-images"
    (evs "{\"type\":\"image_generation.partial_image\"}"
       "{\"type\":\"error\",\"error\":{\"message\":\"boom\"}}" "");
  image_case "img_error_nomsg" "route-x"
    (evs "{\"type\":\"error\",\"error\":{}}" "" "");
  image_case "img_no_finish" "openai-images"
    (evs "{\"type\":\"image_generation.partial_image\"}" "{\"type\":\"other\"}" "");
  image_case "img_completed_nob64" "openai-images"
    (evs "{\"type\":\"image_generation.completed\"}" "" "");

  trans_case "tr_ok" "openai-transcription"
    (evs "{\"type\":\"transcript.text.delta\",\"delta\":\"he\"}"
       "{\"type\":\"transcript.text.done\",\"text\":\"hello\",\"language\":\"EN\",\"durationSeconds\":12.5,\"usage\":{\"seconds\":13}}"
       "");
  trans_case "tr_duration_fallback" "r"
    (evs
       "{\"type\":\"transcript.text.done\",\"text\":\"x\",\"durationSeconds\":\"no\",\"duration\":3}"
       "" "");
  trans_case "tr_duration_string" "r"
    (evs "{\"type\":\"transcript.text.done\",\"text\":\"x\",\"duration\":\"2\"}" "" "");
  trans_case "tr_error" "r"
    (evs "{\"type\":\"error\",\"error\":{\"message\":\"bad audio\"}}" "" "");
  trans_case "tr_no_done" "r"
    (evs "{\"type\":\"transcript.text.delta\",\"delta\":\"he\"}" "" "");
  trans_case "tr_done_twice" "r"
    (evs "{\"type\":\"transcript.text.done\",\"text\":\"first\"}"
       "{\"type\":\"transcript.text.done\",\"text\":\"second\",\"language\":\"fr\"}" "");
  trans_case "tr_huge_duration" "r"
    (evs
       "{\"type\":\"transcript.text.done\",\"text\":\"x\",\"durationSeconds\":1e999}"
       "" "")
