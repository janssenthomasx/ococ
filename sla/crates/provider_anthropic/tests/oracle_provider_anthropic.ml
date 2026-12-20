(* Differential oracle for provider_anthropic: runs the real
   lib/provider_anthropic.ml (with verbatim dependency surfaces
   in oracle_src) and prints one canonical line per case; the
   SLA harness mirrors it. *)

open Provider_anthropic

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 || Char.code c >= 0x7f ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let opt_str = function None -> "-" | Some s -> esc s
let opt_int = function None -> "-" | Some i -> string_of_int i
let bool_s b = if b then "true" else "false"
let opt_bool = function None -> "-" | Some b -> bool_s b

let show_float f =
  if Float.is_nan f then "nan"
  else if f = infinity then "inf"
  else if f = neg_infinity then "-inf"
  else Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let opt_float = function None -> "-" | Some f -> show_float f
let json_s j = esc (Provider_openai.json_to_string j)
let opt_json = function None -> "-" | Some j -> json_s j

let j s =
  match Stream.Json.parse_opt s with
  | Some value -> value
  | None -> failwith ("bad test json: " ^ s)

let show_error (e : Provider_openai.error) =
  let http =
    match e.http with
    | None -> "-"
    | Some h ->
        Printf.sprintf "%s,%d,[%s]" (esc h.Provider_error.url) h.status
          (String.concat ";"
             (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) h.headers))
  in
  String.concat "|"
    [
      esc e.message;
      esc e.problem;
      opt_int e.status;
      opt_str e.code;
      opt_int e.retry_after_ms;
      opt_str e.body;
      http;
      opt_str e.cause;
    ]

let show_usage (u : Turn.usage) =
  String.concat "|"
    [
      opt_float u.contextTokens;
      opt_float u.inputTokens;
      opt_float u.outputTokens;
      opt_float u.nonCachedInputTokens;
      opt_float u.cacheReadInputTokens;
      opt_float u.cacheWriteInputTokens;
      opt_float u.reasoningTokens;
      opt_float u.totalTokens;
      opt_float u.cost_usd;
      opt_str u.cost_source;
    ]

let opt_usage = function None -> "-" | Some u -> show_usage u

let show_native = function
  | None -> "-"
  | Some fields -> json_s (Message.Object fields)

let show_event = function
  | Turn.Text_start { id; native } ->
      Printf.sprintf "text-start|%s|%s" (esc id) (show_native native)
  | Turn.Text_delta { id; text; native } ->
      Printf.sprintf "text-delta|%s|%s|%s" (esc id) (esc text)
        (show_native native)
  | Turn.Text_end { id; text; native } ->
      Printf.sprintf "text-end|%s|%s|%s" (esc id) (opt_str text)
        (show_native native)
  | Turn.Reasoning_start { id; native } ->
      Printf.sprintf "reasoning-start|%s|%s" (esc id) (show_native native)
  | Turn.Reasoning_delta { id; text; native } ->
      Printf.sprintf "reasoning-delta|%s|%s|%s" (esc id) (esc text)
        (show_native native)
  | Turn.Reasoning_end { id; text; native } ->
      Printf.sprintf "reasoning-end|%s|%s|%s" (esc id) (opt_str text)
        (show_native native)
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native } ->
      Printf.sprintf "tool-input-start|%s|%s|%s|%s|%s" (esc id) (esc name)
        (opt_str namespace) (opt_bool providerExecuted) (show_native native)
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      Printf.sprintf "tool-input-delta|%s|%s|%s|%s" (esc id) (esc name)
        (opt_str namespace) (esc text)
  | Turn.Tool_input_end { id; name; namespace; native } ->
      Printf.sprintf "tool-input-end|%s|%s|%s|%s" (esc id) (esc name)
        (opt_str namespace) (show_native native)
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      Printf.sprintf "tool-input-error|%s|%s|%s|%s" (esc id) (esc name)
        (opt_str namespace) (esc raw)
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      Printf.sprintf "tool-call|%s|%s|%s|%s|%s|%s" (esc id) (esc name)
        (opt_str namespace) (json_s input) (opt_bool providerExecuted)
        (show_native native)
  | Turn.Tool_result
      { id; name; namespace; result; providerExecuted; native; metadata } ->
      Printf.sprintf "tool-result|%s|%s|%s|%s|%s|%s|%s" (esc id) (esc name)
        (opt_str namespace) (json_s result) (opt_bool providerExecuted)
        (show_native native) (show_native metadata)
  | Turn.Finish { finish; usage; native } ->
      Printf.sprintf "finish|%s|%s|%s|%s|%s"
        (Turn.finish_reason_to_string finish.reason)
        (opt_str finish.detail) (opt_str finish.raw) (opt_usage usage)
        (show_native native)
  | Turn.Compaction { provider; id; representation } ->
      Printf.sprintf "compaction|%s|%s|%s" (esc provider) (opt_str id)
        (match representation with
         | Turn.Encrypted data -> "encrypted:" ^ esc data
         | Turn.Summary text -> "summary:" ^ opt_str text)
  | Turn.Raw value -> Printf.sprintf "raw|%s" (json_s value)
  | _ -> "other-event"

let show_result label = function
  | Ok events ->
      Printf.printf "%s ok %d\n" label (List.length events);
      List.iter (fun e -> Printf.printf "%s ev %s\n" label (show_event e)) events
  | Error e -> Printf.printf "%s error %s\n" label (show_error e)

let show_json_or_raised label f =
  match (try Ok (f ()) with Failure msg -> Error msg) with
  | Ok value -> Printf.printf "%s json %s\n" label (json_s value)
  | Error msg -> Printf.printf "%s raised %s\n" label (esc msg)

let show_body label request = show_json_or_raised label (fun () -> body request)

let show_seq label ?metadata_key ?include_raw payloads =
  let parser = create_parser ?metadata_key ?include_raw () in
  List.iteri
    (fun i payload ->
      show_result (Printf.sprintf "%s step%d" label i) (step parser payload))
    payloads;
  Printf.printf "%s state finished=%s usage=%s\n" label
    (bool_s parser.finished) (opt_usage parser.usage)

let tool name description schema =
  Provider_openai.make_tool ~name ~description ~input_schema:(j schema) ()

let call id name input : Provider_openai.tool_call =
  { id; name; input = j input; native = None }

let asset_bytes data media_type : Ai_core.Media.asset =
  { Ai_core.Media.source = Ai_core.Media.Bytes { data; media_type }; media_type }

let asset_base64 data media_type : Ai_core.Media.asset =
  {
    Ai_core.Media.source = Ai_core.Media.Base64 { data; media_type };
    media_type;
  }

let asset_url url media_type : Ai_core.Media.asset =
  {
    Ai_core.Media.source =
      Ai_core.Media.Url { url; media_type = Some media_type; expires_at = None };
    media_type;
  }

let asset_ref provider id media_type : Ai_core.Media.asset =
  {
    Ai_core.Media.source =
      Ai_core.Media.Ref { provider; id; media_type = Some media_type };
    media_type;
  }

let part_text text = Ai_core.Content_part.Text text

let part_media ?filename asset =
  Ai_core.Content_part.Media { asset; filename; native = None }

let req model messages = default_request ~model messages

module CP = Ai_core.Cache_policy

let hint ?ttl () : CP.hint = { ttl }

let manual ?(tools = []) ?(system = []) ?(messages = []) () : CP.manual =
  { tool_hints = tools; system_hints = system; message_hints = messages }

let () =
  Printf.printf "adapter %s\n" adapter;
  Printf.printf "default_base_url %s\n" default_base_url;
  Printf.printf "path %s\n" path;
  Printf.printf "default_max_tokens %d\n" default_max_tokens;
  Printf.printf "min_thinking_budget %d\n" min_thinking_budget;
  Printf.printf "thinking_binding_beta %s\n" thinking_binding_beta;
  Printf.printf "headers %s\n"
    (String.concat ","
       (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) headers));
  Printf.printf "sse_events %s\n" (String.concat "," sse_events);
  (* scrub_tool_call_id *)
  List.iter
    (fun id ->
      Printf.printf "scrub %s -> %s\n" (esc id) (esc (scrub_tool_call_id id)))
    [
      "toolu_01ABC-xyz";
      "call.1/2:3";
      "";
      "a b\tc";
      "id\xc3\xa9\xe2\x82\xac";
      "ALL_OK-123";
      "a.b_c-d";
    ];
  (* fit_thinking_budget *)
  List.iter
    (fun (budget, max_tokens) ->
      Printf.printf "fit %d %d -> %d\n" budget max_tokens
        (fit_thinking_budget budget max_tokens))
    [
      (0, 32000); (-1, 32000); (1023, 32000); (1024, 32000); (16000, 32000);
      (16001, 32000); (100000, 32000); (500, 1000); (501, 1000); (500, 999);
      (501, 999); (1, 1); (2, 1); (0, 0); (5, 0); (-5, -10); (100, 2048);
      (1025, 2048); (2048, 2048); (2049, 2049); (1073741824, 2147483647);
    ];
  (* supports_thinking_block_binding *)
  List.iter
    (fun (capability, model) ->
      Printf.printf "binding cap=%s %s -> %s\n" (opt_bool capability)
        (esc model)
        (bool_s (supports_thinking_block_binding ?capability model)))
    [
      (None, "claude-sonnet-5-1");
      (None, "claude-opus-4-8");
      (None, "claude-5");
      (None, "claude-sonnet-5");
      (None, "claude-sonnet-5.1-x");
      (None, "claude-sonnet-4-5-20250929");
      (None, "claude-opus-5-1@2026");
      (None, "CLAUDE-SONNET-5-2");
      (None, "anthropic/claude-5-2");
      (None, "x.claude-5-1");
      (None, "claude-5-10");
      (None, "claude-6");
      (None, "claude-4-9");
      (None, "gpt-5");
      (None, "claude--5");
      (None, "claude-5-1x");
      (None, "claude-05-01");
      (None, "claude-5-123");
      (None, "claude-5-1:beta");
      (None, "claude-5-01-20260101");
      (None, "claude-51");
      (None, "claude-5-0");
      (None, "");
      (None, "claude-");
      (None, "claude-x-5-1");
      (None, "preclaude-5-1");
      (None, "a/claude-opus-5");
      (Some true, "gpt-5");
      (Some false, "claude-sonnet-5-1");
    ];
  (* map_finish_reason *)
  List.iter
    (fun reason ->
      Printf.printf "finish %s -> %s\n" (opt_str reason)
        (Turn.finish_reason_to_string (map_finish_reason reason)))
    [
      Some "end_turn"; Some "stop_sequence"; Some "pause_turn";
      Some "max_tokens"; Some "model_context_window_exceeded";
      Some "tool_use"; Some "refusal"; Some "error"; Some ""; Some "END_TURN";
      None;
    ];
  (* required_betas *)
  let betas label ?existing body_json =
    Printf.printf "betas %s -> %s\n" label
      (esc (required_betas ?existing (j body_json)))
  in
  betas "b-min" {|{"messages":[]}|};
  betas "b-nomsg" {|{}|};
  betas "b-existing" ~existing:"custom-1, interleaved-thinking-2025-05-14,, custom-1 ,x-2"
    {|{"messages":[]}|};
  betas "b-compact-edits" {|{"context_management":{"edits":[{"type":"compact_20260112"}]},"messages":[]}|};
  betas "b-compact-edits-empty" {|{"context_management":{"edits":[]},"messages":[]}|};
  betas "b-compact-block"
    {|{"messages":[{"role":"assistant","content":[{"type":"compaction","content":"s"}]}]}|};
  betas "b-output-config"
    {|{"messages":[{"role":"system","content":[],"output_config":{"effort":"low"}}]}|};
  betas "b-output-config-user"
    {|{"messages":[{"role":"user","content":[],"output_config":{}}]}|};
  betas "b-inline-tools"
    {|{"messages":[{"role":"system","content":[{"type":"tool_addition"}]}]}|};
  betas "b-inline-tools-removal"
    {|{"messages":[{"role":"system","content":[{"type":"tool_removal"}]}]}|};
  betas "b-speed" {|{"speed":"fast","messages":[]}|};
  betas "b-thinking-binding"
    {|{"thinking":{"type":"adaptive","block_binding":{}},"messages":[]}|};
  betas "b-thinking-binding-disabled"
    {|{"thinking":{"type":"disabled","block_binding":{}},"messages":[]}|};
  betas "b-thinking-binding-between"
    {|{"thinking":{"type":"between_tools","block_binding":{}},"messages":[]}|};
  betas "b-thinking-nobinding" {|{"thinking":{"type":"adaptive"},"messages":[]}|};
  betas "b-all"
    {|{"speed":"fast","thinking":{"type":"enabled","block_binding":{}},"context_management":{"edits":[{}]},"messages":[{"role":"system","content":[{"type":"tool_addition"}],"output_config":{}}]}|};
  betas "b-msg-notobj" {|{"messages":[42,{"role":"system","content":"x"}]}|};
  betas "b-existing-empty" ~existing:"" {|{"messages":[]}|};
  betas "b-existing-ws" ~existing:"  ,  " {|{"messages":[]}|};
  (* map_usage *)
  let usage label json =
    Printf.printf "usage %s -> %s\n" label
      (opt_usage (map_usage (Option.map j json)))
  in
  usage "u-none" None;
  usage "u-empty" (Some {|{}|});
  usage "u-basic" (Some {|{"input_tokens":100,"output_tokens":50}|});
  usage "u-cache"
    (Some
       {|{"input_tokens":100,"cache_read_input_tokens":30,"cache_creation_input_tokens":20,"output_tokens":50}|});
  usage "u-floats" (Some {|{"input_tokens":100.5,"output_tokens":0.25}|});
  usage "u-strings" (Some {|{"input_tokens":"100","output_tokens":true}|});
  usage "u-reasoning"
    (Some
       {|{"input_tokens":10,"output_tokens":90,"output_tokens_details":{"thinking_tokens":40}}|});
  usage "u-reasoning-nodetails" (Some {|{"output_tokens":90}|});
  usage "u-iterations"
    (Some
       {|{"iterations":[{"input_tokens":10,"output_tokens":5},{"input_tokens":20,"output_tokens":7,"cache_read_input_tokens":3}]}|});
  usage "u-iterations-empty"
    (Some {|{"iterations":[],"input_tokens":10,"output_tokens":5}|});
  usage "u-iterations-nonarray"
    (Some {|{"iterations":{},"input_tokens":10,"output_tokens":5}|});
  usage "u-context"
    (Some
       {|{"iterations":[{"type":"message","input_tokens":10,"cache_read_input_tokens":1,"cache_creation_input_tokens":2},{"type":"other","input_tokens":99},{"type":"fallback_message","input_tokens":30}]}|});
  usage "u-context-none"
    (Some {|{"iterations":[{"type":"other","input_tokens":99}]}|});
  usage "u-context-single" (Some {|{"type":"message","input_tokens":10}|});
  usage "u-cost" (Some {|{"input_tokens":1,"cost":0.25}|});
  usage "u-cost-zero" (Some {|{"cost":0}|});
  usage "u-cost-negative" (Some {|{"cost":-1,"copilot_usage":{"total_nano_aiu":25000000000}}|});
  usage "u-cost-inf" (Some {|{"cost":1e999,"copilot_usage":{"total_nano_aiu":100000000000}}|});
  usage "u-copilot-only" (Some {|{"copilot_usage":{"total_nano_aiu":123456789}}|});
  usage "u-copilot-negative" (Some {|{"copilot_usage":{"total_nano_aiu":-5}}|});
  usage "u-copilot-string" (Some {|{"copilot_usage":{"total_nano_aiu":"5"}}|});
  usage "u-cost-string" (Some {|{"cost":"0.5"}|});
  usage "u-big" (Some {|{"input_tokens":9007199254740993,"output_tokens":1}|});
  usage "u-neg" (Some {|{"input_tokens":-5,"output_tokens":-2}|});
  (* merge_usage *)
  let merge label left right =
    Printf.printf "merge %s -> %s\n" label
      (opt_usage
         (merge_usage (map_usage (Option.map j left))
            (map_usage (Option.map j right))))
  in
  merge "m-none-none" None None;
  merge "m-none-some" None (Some {|{"input_tokens":5}|});
  merge "m-some-none" (Some {|{"input_tokens":5}|}) None;
  merge "m-pick"
    (Some {|{"input_tokens":100,"output_tokens":10,"cost":1.5}|})
    (Some {|{"output_tokens":20}|});
  merge "m-recompute"
    (Some {|{"input_tokens":100}|})
    (Some {|{"cache_read_input_tokens":5}|});
  merge "m-context"
    (Some {|{"type":"message","input_tokens":10}|})
    (Some {|{"output_tokens":3}|});
  merge "m-cost-pick"
    (Some {|{"cost":1.5}|})
    (Some {|{"input_tokens":3}|});
  (* error_of_event *)
  let err label ?raw json =
    Printf.printf "err %s -> %s\n" label
      (show_error (error_of_event ?raw (j json)))
  in
  err "e-basic" {|{"type":"error","error":{"type":"overloaded_error","message":"Overloaded"}}|};
  err "e-raw" ~raw:"RAWBYTES" {|{"error":{"type":"api_error","message":"boom"}}|};
  err "e-msg-number" {|{"error":{"type":"api_error","message":42}}|};
  err "e-msg-null" {|{"error":{"type":"api_error","message":null}}|};
  err "e-msg-bool" {|{"error":{"message":true}}|};
  err "e-no-error" {|{"type":"error"}|};
  err "e-empty" {|{"error":{}}|};
  err "e-type-only" {|{"error":{"type":"rate_limit_error"}}|};
  err "e-msg-only" {|{"error":{"message":"slow down"}}|};
  err "e-empty-strings" {|{"error":{"type":"","message":""}}|};
  err "e-auth" {|{"error":{"type":"authentication_error","message":"invalid x-api-key"}}|};
  err "e-invalid-request" {|{"error":{"type":"invalid_request_error","message":"messages: field required"}}|};
  err "e-error-string" {|{"error":"oops"}|};
  err "e-error-null" {|{"error":null}|};
  err "e-raw-default" {|{"error":{"type":"x","message":"y"},"extra":[1,2.5]}|};
  (* lower_media_part / lower_content_block *)
  let media label asset filename =
    show_json_or_raised label (fun () -> lower_media_part asset filename)
  in
  media "md-image-bytes" (asset_bytes "\x89PNGdata" "image/png") None;
  media "md-image-b64" (asset_base64 "aGVsbG8=" "image/jpeg") None;
  media "md-image-url" (asset_url "https://x/y.png" "image/png") None;
  media "md-image-ref" (asset_ref "anthropic" "file_1" "image/png") None;
  media "md-video-bytes" (asset_bytes "vid" "video/mp4") None;
  media "md-video-url" (asset_url "https://x/v.mp4" "video/mp4") None;
  media "md-pdf-bytes" (asset_bytes "%PDF" "application/pdf") (Some "doc.pdf");
  media "md-pdf-url" (asset_url "https://x/d.pdf" "application/pdf") None;
  media "md-pdf-ref" (asset_ref "anthropic" "file_2" "application/pdf") (Some "r.pdf");
  media "md-text-bytes" (asset_bytes "hello world" "text/plain") (Some "n.txt");
  media "md-text-b64" (asset_base64 "aGVsbG8=" "text/plain") None;
  media "md-text-url" (asset_url "https://x/n.txt" "text/plain") None;
  media "md-text-ref" (asset_ref "anthropic" "file_3" "text/plain") None;
  media "md-audio" (asset_bytes "snd" "audio/mpeg") None;
  media "md-params" (asset_bytes "x" "image/png; charset=binary") None;
  media "md-upper" (asset_bytes "x" "IMAGE/PNG") None;
  media "md-upper-type" (asset_bytes "x" "Image/Png") None;
  media "md-empty-type" (asset_bytes "x" "") None;
  media "md-text-upper" (asset_bytes "hi" "TEXT/PLAIN") None;
  media "md-pdf-upper" (asset_bytes "%PDF" "Application/PDF") None;
  media "md-video-ref" (asset_ref "anthropic" "file_4" "video/webm") None;
  media "md-image-nofilename-pdf" (asset_bytes "%PDF" "application/pdf") None;
  (* lower_message *)
  let lower label ?provider message =
    show_json_or_raised label (fun () -> lower_message ?provider message)
  in
  lower "lm-system-update" (System_update "be nice");
  lower "lm-tools-update"
    (Tools_update
       {
         add = [ tool "search" "Search it" {|{"type":"object"}|} ];
         remove = [ "old_tool" ];
         text = Some "tools changed";
       });
  lower "lm-tools-update-empty" (Tools_update { add = []; remove = []; text = None });
  lower "lm-user" (User "hi there");
  lower "lm-user-empty" (User "");
  lower "lm-assistant"
    (Assistant
       {
         text = "answer";
         thinking = Some "ponder";
         signature = Some "sig1";
         tool_calls = [ call "call.1" "search" {|{"q":"x"}|} ];
       });
  lower "lm-assistant-empty"
    (Assistant { text = ""; thinking = None; signature = None; tool_calls = [] });
  lower "lm-assistant-thinking-nosig"
    (Assistant
       { text = ""; thinking = Some "t"; signature = None; tool_calls = [] });
  lower "lm-assistant-sig-nothinking"
    (Assistant
       { text = "x"; thinking = None; signature = Some "sig"; tool_calls = [] });
  lower "lm-assistant-multicall"
    (Assistant
       {
         text = "";
         thinking = None;
         signature = None;
         tool_calls =
           [ call "a/1" "f" {|{}|}; call "b 2" "g" {|{"n":1.5}|} ];
       });
  lower "lm-user-content"
    (User_content
       [
         part_text "look";
         part_media (asset_bytes "img" "image/png");
         part_text "done";
       ]);
  lower "lm-assistant-content"
    (Assistant_content [ part_text " one "; part_text "  "; part_text "two" ]);
  lower "lm-assistant-content-media"
    (Assistant_content [ part_media (asset_bytes "img" "image/png") ]);
  lower "lm-assistant-content-empty" (Assistant_content []);
  lower "lm-hosted"
    (Assistant_hosted
       {
         calls = [ call "srv.1" "web_search" {|{"query":"q"}|} ];
         results = [ ("srv.1", "web_search", j {|[{"type":"web_search_result","url":"u"}]|}) ];
       });
  lower "lm-hosted-code"
    (Assistant_hosted
       {
         calls = [];
         results = [ ("c1", "code_execution", j {|{"stdout":"hi"}|}) ];
       });
  lower "lm-hosted-fetch"
    (Assistant_hosted
       { calls = []; results = [ ("f1", "web_fetch", j {|"page"|}) ] });
  lower "lm-hosted-unknown"
    (Assistant_hosted
       { calls = []; results = [ ("x1", "bash", j {|{}|}) ] });
  lower "lm-compaction"
    (Assistant_compaction { provider = "anthropic"; text = Some "summary text" });
  lower "lm-compaction-other"
    (Assistant_compaction { provider = "openai"; text = Some "summary text" });
  lower "lm-compaction-none"
    (Assistant_compaction { provider = "anthropic"; text = None });
  lower "lm-compaction-custom-provider" ~provider:"custom"
    (Assistant_compaction { provider = "custom"; text = Some "s" });
  lower "lm-effort" (Effort_update (Some "low"));
  lower "lm-effort-none" (Effort_update None);
  lower "lm-tool-result" (Tool_result { id = "call.1"; content = "out"; is_error = false });
  lower "lm-tool-result-error"
    (Tool_result { id = "call.1"; content = "bad"; is_error = true });
  lower "lm-tool-result-content"
    (Tool_result_content
       {
         id = "c2";
         content = [ part_text "res"; part_media (asset_bytes "i" "image/gif") ];
         is_error = true;
       });
  (* body: basics *)
  show_body "b-min" (req "claude-sonnet-4-5" [ User "hi" ]);
  show_body "b-system"
    { (req "claude-sonnet-4-5" [ User "hi" ]) with system = [ "sys one"; ""; "sys two" ] };
  show_body "b-system-all-empty"
    { (req "claude-sonnet-4-5" [ User "hi" ]) with system = [ ""; "" ] };
  show_body "b-max-tokens"
    { (req "m" [ User "hi" ]) with max_tokens = Some 100 };
  show_body "b-sampling"
    {
      (req "m" [ User "hi" ]) with
      temperature = Some 0.7;
      top_p = Some 0.95;
      top_k = Some 40;
      stop_sequences = Some [ "STOP"; "END" ];
    };
  show_body "b-sampling-floats"
    {
      (req "m" [ User "hi" ]) with
      temperature = Some 1.0;
      top_p = Some 0.30000000000000004;
    };
  show_body "b-sampling-negzero"
    { (req "m" [ User "hi" ]) with temperature = Some (-0.0) };
  show_body "b-sampling-big"
    { (req "m" [ User "hi" ]) with temperature = Some 1e20; top_p = Some 5e-324 };
  show_body "b-sampling-inf"
    { (req "m" [ User "hi" ]) with temperature = Some infinity };
  show_body "b-sampling-nan"
    { (req "m" [ User "hi" ]) with temperature = Some nan };
  show_body "b-stops-empty"
    { (req "m" [ User "hi" ]) with stop_sequences = Some [] };
  show_body "b-topk-zero" { (req "m" [ User "hi" ]) with top_k = Some 0 };
  show_body "b-no-messages" (req "m" []);
  (* body: tools + tool_choice *)
  let tools2 =
    [ tool "search" "Search" {|{"type":"object","properties":{}}|};
      tool "calc" "Calc" {|{"type":"object"}|} ]
  in
  show_body "b-tools" { (req "m" [ User "hi" ]) with tools = tools2 };
  show_body "b-tools-auto"
    { (req "m" [ User "hi" ]) with tools = tools2; tool_choice = Some Auto };
  show_body "b-tools-any"
    { (req "m" [ User "hi" ]) with tools = tools2; tool_choice = Some Any };
  show_body "b-tools-none"
    { (req "m" [ User "hi" ]) with tools = tools2; tool_choice = Some None_choice };
  show_body "b-tools-tool"
    { (req "m" [ User "hi" ]) with tools = tools2; tool_choice = Some (Tool "calc") };
  show_body "b-choice-notools"
    { (req "m" [ User "hi" ]) with tool_choice = Some Auto };
  show_body "b-choice-adds"
    {
      (req "m"
         [
           User "hi";
           Tools_update { add = tools2; remove = []; text = None };
         ])
      with
      tool_choice = Some Any;
    };
  show_body "b-choice-adds-empty"
    {
      (req "m"
         [ User "hi"; Tools_update { add = []; remove = [ "x" ]; text = None } ])
      with
      tool_choice = Some Any;
    };
  (* body: thinking *)
  show_body "b-think-adaptive"
    { (req "claude-sonnet-4-5" [ User "hi" ]) with thinking = Some Adaptive };
  show_body "b-think-disabled"
    { (req "claude-sonnet-4-5" [ User "hi" ]) with thinking = Some Disabled };
  show_body "b-think-enabled"
    { (req "claude-sonnet-4-5" [ User "hi" ]) with thinking = Some (Enabled 5000) };
  show_body "b-think-enabled-fit"
    {
      (req "claude-sonnet-4-5" [ User "hi" ]) with
      thinking = Some (Enabled 50000);
      max_tokens = Some 8000;
    };
  show_body "b-think-enabled-zero"
    { (req "claude-sonnet-4-5" [ User "hi" ]) with thinking = Some (Enabled 0) };
  show_body "b-think-51"
    { (req "claude-sonnet-5-1" [ User "hi" ]) with thinking = Some Adaptive };
  show_body "b-think-51-none" (req "claude-sonnet-5-1" [ User "hi" ]);
  show_body "b-think-51-disabled"
    { (req "claude-sonnet-5-1" [ User "hi" ]) with thinking = Some Disabled };
  show_body "b-think-51-capfalse"
    {
      (req "claude-sonnet-5-1" [ User "hi" ]) with
      thinking = Some Adaptive;
      block_binding_capability = Some false;
    };
  show_body "b-think-45-captrue"
    {
      (req "claude-sonnet-4-5" [ User "hi" ]) with
      thinking = Some Adaptive;
      block_binding_capability = Some true;
    };
  show_body "b-think-native"
    {
      (req "claude-sonnet-4-5" [ User "hi" ]) with
      native_thinking = Some (j {|{"type":"enabled","budget_tokens":90000,"display":"summarized"}|});
      thinking = Some Disabled;
    };
  show_body "b-think-native-nobudget"
    {
      (req "claude-sonnet-4-5" [ User "hi" ]) with
      native_thinking = Some (j {|{"type":"enabled"}|});
    };
  show_body "b-think-native-floatbudget"
    {
      (req "claude-sonnet-4-5" [ User "hi" ]) with
      native_thinking = Some (j {|{"type":"enabled","budget_tokens":50000.9}|});
    };
  show_body "b-think-native-between"
    {
      (req "claude-sonnet-5-1" [ User "hi" ]) with
      native_thinking = Some (j {|{"type":"between_tools"}|});
    };
  show_body "b-think-native-string"
    {
      (req "claude-sonnet-5-1" [ User "hi" ]) with
      native_thinking = Some (j {|"adaptive"|});
    };
  show_body "b-think-native-binding"
    {
      (req "claude-sonnet-5-1" [ User "hi" ]) with
      native_thinking =
        Some
          (j
             {|{"type":"adaptive","block_binding":{"prefix_mismatch_behavior":"keep","other":1}}|});
    };
  show_body "b-think-native-binding-nonobj"
    {
      (req "claude-sonnet-5-1" [ User "hi" ]) with
      native_thinking = Some (j {|{"type":"adaptive","block_binding":"x"}|});
    };
  show_body "b-think-native-binding-noprefix"
    {
      (req "claude-sonnet-5-1" [ User "hi" ]) with
      native_thinking =
        Some (j {|{"type":"adaptive","block_binding":{"other":2}}|});
    };
  show_body "b-think-native-dupbudget"
    {
      (req "claude-sonnet-4-5" [ User "hi" ]) with
      native_thinking =
        Some (j {|{"type":"enabled","budget_tokens":10,"budget_tokens":90000}|});
    };
  (* body: context management *)
  let cm label json =
    show_body label
      {
        (req "m" [ User "hi" ]) with
        native_context_management = Some (j json);
      }
  in
  cm "b-cm-basic" {|{"edits":[{"type":"compact_20260112"}]}|};
  cm "b-cm-trigger"
    {|{"edits":[{"type":"compact_20260112","trigger":{"type":"input_tokens","value":50000}}]}|};
  cm "b-cm-trigger-low"
    {|{"edits":[{"type":"compact_20260112","trigger":{"type":"input_tokens","value":49999}}]}|};
  cm "b-cm-trigger-type"
    {|{"edits":[{"type":"compact_20260112","trigger":{"type":"tokens","value":60000}}]}|};
  cm "b-cm-trigger-float"
    {|{"edits":[{"type":"compact_20260112","trigger":{"type":"input_tokens","value":50000.0}}]}|};
  cm "b-cm-trigger-string"
    {|{"edits":[{"type":"compact_20260112","trigger":{"type":"input_tokens","value":"50000"}}]}|};
  cm "b-cm-trigger-novalue"
    {|{"edits":[{"type":"compact_20260112","trigger":{"type":"input_tokens"}}]}|};
  cm "b-cm-badtype" {|{"edits":[{"type":"compact_20250101"}]}|};
  cm "b-cm-notype" {|{"edits":[{}]}|};
  cm "b-cm-noedits" {|{}|};
  cm "b-cm-edits-nonarray" {|{"edits":{}}|};
  cm "b-cm-edits-empty" {|{"edits":[]}|};
  cm "b-cm-pause-camel"
    {|{"edits":[{"type":"compact_20260112","pauseAfterCompaction":true,"instructions":"keep code"}]}|};
  cm "b-cm-pause-snake"
    {|{"edits":[{"type":"compact_20260112","pause_after_compaction":false}]}|};
  cm "b-cm-pause-both"
    {|{"edits":[{"type":"compact_20260112","pauseAfterCompaction":true,"pause_after_compaction":false}]}|};
  cm "b-cm-unknown-drop"
    {|{"edits":[{"type":"compact_20260112","mystery":1}],"other":2}|};
  cm "b-cm-multi"
    {|{"edits":[{"type":"compact_20260112"},{"type":"compact_20260112","instructions":"x"}]}|};
  (* body: output_config / passthrough *)
  show_body "b-out-effort" { (req "m" [ User "hi" ]) with output_effort = Some "low" };
  show_body "b-out-format"
    {
      (req "m" [ User "hi" ]) with
      output_format = Some (j {|{"type":"json_schema","schema":{"type":"object"}}|});
    };
  show_body "b-out-both"
    {
      (req "m" [ User "hi" ]) with
      output_effort = Some "max";
      output_format = Some (j {|{"type":"json_schema"}|});
    };
  show_body "b-passthrough"
    {
      (req "m" [ User "hi" ]) with
      cache_control = Some (j {|{"type":"ephemeral","ttl":"1h"}|});
      container = Some (j {|{"id":"c1"}|});
      inference_geo = Some "us";
      metadata = Some (j {|{"user_id":"u1"}|});
      service_tier = Some "auto";
      speed = Some "fast";
    };
  (* body: cache placement *)
  let conv =
    [
      User "first";
      Assistant
        { text = "reply"; thinking = None; signature = None; tool_calls = [] };
      User "second";
    ]
  in
  show_body "b-cache-auto"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
    };
  show_body "b-cache-off"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
      cache_auto = false;
    };
  show_body "b-cache-none-policy"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
      cache = Some CP.None_policy;
    };
  show_body "b-cache-auto-policy"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
      cache = Some CP.Auto;
    };
  show_body "b-cache-object"
    {
      (req "m" conv) with
      system = [ "sys a"; "sys b"; "sys c" ];
      tools = tools2;
      cache =
        Some
          (CP.Object
             {
               tools = Some false;
               system = None;
               messages = Some (Some CP.Latest_user_message);
               ttl = Some "1h";
             });
    };
  show_body "b-cache-object-nomsg"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
      cache =
        Some
          (CP.Object
             { tools = None; system = Some false; messages = Some None; ttl = None });
    };
  show_body "b-cache-object-inherit"
    {
      (req "m" conv) with
      system = [ "sys" ];
      cache =
        Some
          (CP.Object
             { tools = None; system = None; messages = None; ttl = None });
    };
  show_body "b-cache-tail2"
    {
      (req "m"
         (conv
         @ [
             Assistant
               {
                 text = "r2";
                 thinking = None;
                 signature = None;
                 tool_calls = [];
               };
             User "third";
           ]))
      with
      cache =
        Some
          (CP.Object
             {
               tools = Some false;
               system = Some false;
               messages = Some (Some (CP.Tail 2));
               ttl = None;
             });
    };
  show_body "b-cache-latest-assistant"
    {
      (req "m" conv) with
      cache =
        Some
          (CP.Object
             {
               tools = Some false;
               system = Some false;
               messages = Some (Some CP.Latest_assistant);
               ttl = None;
             });
    };
  show_body "b-cache-noexplicit"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
      cache_explicit = Some CP.No_explicit;
    };
  show_body "b-cache-targets"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
      cache_explicit =
        Some
          (CP.Explicit_targets
             { targets = [ "system"; "messages" ]; max_breakpoints = None });
    };
  show_body "b-cache-targets-cap1"
    {
      (req "m" conv) with
      system = [ "sys a"; "sys b" ];
      tools = tools2;
      cache_explicit =
        Some
          (CP.Explicit_targets
             {
               targets = [ "tools"; "system"; "messages" ];
               max_breakpoints = Some 1;
             });
    };
  show_body "b-cache-manual"
    {
      (req "m" conv) with
      system = [ "sys" ];
      tools = tools2;
      cache_manual =
        manual ~tools:[ (0, hint ~ttl:"5m" ()) ] ~system:[ (0, hint ()) ]
          ~messages:[ ((0, 0), hint ~ttl:"1h" ()) ] ();
    };
  show_body "b-cache-manual-over"
    {
      (req "m"
         [
           User_content [ part_text "a"; part_text "b" ];
           User_content [ part_text "c"; part_text "d" ];
           User "e";
         ])
      with
      system = [ "s1"; "s2" ];
      tools = tools2;
      cache_manual =
        manual ~tools:[ (1, hint ()) ] ~system:[ (0, hint ()); (1, hint ()) ]
          ~messages:
            [
              ((0, 0), hint ()); ((0, 1), hint ()); ((1, 0), hint ());
              ((1, 1), hint ()); ((2, 0), hint ());
            ]
          ();
    };
  show_body "b-cache-reasoning-nomark"
    {
      (req "m"
         [
           Assistant
             {
               text = "ans";
               thinking = Some "th";
               signature = Some "sg";
               tool_calls = [ call "c1" "f" {|{}|} ];
             };
         ])
      with
      cache_manual =
        manual ~messages:[ ((0, 0), hint ()); ((0, 1), hint ()); ((0, 2), hint ()) ] ();
    };
  show_body "b-cache-toolresult-mark"
    {
      (req "m"
         [
           User "go";
           Assistant
             {
               text = "";
               thinking = None;
               signature = None;
               tool_calls = [ call "c1" "f" {|{}|} ];
             };
           Tool_result { id = "c1"; content = "done"; is_error = false };
         ])
      with
      cache =
        Some
          (CP.Object
             {
               tools = Some false;
               system = Some false;
               messages = Some (Some CP.Latest_user_message);
               ttl = None;
             });
    };
  show_body "b-cache-empty-assistant"
    {
      (req "m"
         [
           User "hi";
           Assistant
             { text = ""; thinking = None; signature = None; tool_calls = [] };
         ])
      with
      cache =
        Some
          (CP.Object
             {
               tools = Some false;
               system = Some false;
               messages = Some (Some CP.Latest_assistant);
               ttl = None;
             });
    };
  show_body "b-cache-compaction-part"
    {
      (req "m"
         [
           Assistant_compaction { provider = "anthropic"; text = Some "sum" };
           User "next";
         ])
      with
      cache_manual = manual ~messages:[ ((0, 0), hint ()) ] ();
    };
  show_body "b-cache-system-index-gap"
    {
      (req "m" [ User "hi" ]) with
      system = [ ""; "real sys" ];
      cache_manual = manual ~system:[ (0, hint ()) ] ();
    };
  show_body "b-cache-effort-marker-tail"
    {
      (req "m" [ User "a"; Effort_update (Some "low"); User "b" ]) with
      cache =
        Some
          (CP.Object
             {
               tools = Some false;
               system = Some false;
               messages = Some (Some (CP.Tail 1));
               ttl = None;
             });
    };
  show_body "b-cache-media-mark"
    {
      (req "m"
         [
           User_content
             [ part_media (asset_bytes "i" "image/png"); part_text "see" ];
         ])
      with
      cache_manual = manual ~messages:[ ((0, 0), hint ()) ] ();
    };
  (* body: system/tool update holding *)
  show_body "b-hold-first" (req "claude-sonnet-4-5" [ System_update "note"; User "hi" ]);
  show_body "b-hold-native-first"
    (req "claude-opus-4-8" [ System_update "note"; User "hi" ]);
  show_body "b-hold-native-after-user"
    (req "claude-opus-4-8"
       [
         User "hi";
         System_update "note";
         Assistant
           { text = "ok"; thinking = None; signature = None; tool_calls = [] };
       ]);
  show_body "b-hold-wrapped-after-user"
    (req "claude-sonnet-4-5"
       [
         User "hi";
         System_update "note <&> \"q\"";
         Assistant
           { text = "ok"; thinking = None; signature = None; tool_calls = [] };
       ]);
  show_body "b-hold-wrapped-at-end"
    (req "claude-sonnet-4-5" [ User "hi"; System_update "note" ]);
  show_body "b-hold-native-at-end"
    (req "claude-opus-4-8" [ User "hi"; System_update "note" ]);
  show_body "b-hold-after-assistant"
    (req "claude-sonnet-4-5"
       [
         User "hi";
         Assistant
           { text = "ok"; thinking = None; signature = None; tool_calls = [] };
         System_update "note";
       ]);
  show_body "b-hold-after-assistant-native"
    (req "claude-opus-4-8"
       [
         User "hi";
         Assistant
           { text = "ok"; thinking = None; signature = None; tool_calls = [] };
         System_update "note";
       ]);
  show_body "b-hold-server-paused"
    (req "claude-opus-4-8"
       [
         User "hi";
         Assistant_hosted
           { calls = [ call "s1" "web_search" {|{"query":"q"}|} ]; results = [] };
         System_update "note";
         Assistant
           { text = "ok"; thinking = None; signature = None; tool_calls = [] };
       ]);
  show_body "b-hold-tools-native"
    (req "claude-opus-4-8"
       [
         User "hi";
         Tools_update
           {
             add = [ tool "newt" "New" {|{"type":"object"}|} ];
             remove = [ "oldt" ];
             text = Some "changed";
           };
         Assistant
           { text = "ok"; thinking = None; signature = None; tool_calls = [] };
       ]);
  show_body "b-hold-tools-wrapped"
    (req "claude-sonnet-4-5"
       [
         User "hi";
         Tools_update
           {
             add = [ tool "newt" "New" {|{"type":"object"}|} ];
             remove = [ "oldt" ];
             text = Some "changed";
           };
         Assistant
           { text = "ok"; thinking = None; signature = None; tool_calls = [] };
       ]);
  show_body "b-hold-tools-wrapped-notext"
    (req "claude-sonnet-4-5"
       [
         User "hi";
         Tools_update
           {
             add = [ tool "newt" "New" {|{"type":"object"}|} ];
             remove = [];
             text = None;
           };
       ]);
  show_body "b-hold-multi"
    (req "claude-sonnet-4-5"
       [
         System_update "first";
         System_update "second";
         User "hi";
         System_update "third";
       ]);
  show_body "b-hold-effort-interleave"
    (req "claude-sonnet-4-5"
       [ System_update "note"; Effort_update (Some "low"); User "hi" ]);
  show_body "b-hold-override-true"
    {
      (req "claude-sonnet-4-5" [ User "hi"; System_update "note" ]) with
      system_updates = Some true;
    };
  show_body "b-hold-override-false"
    {
      (req "claude-opus-4-8" [ User "hi"; System_update "note" ]) with
      system_updates = Some false;
    };
  show_body "b-hold-model-sonnet5"
    (req "claude-sonnet-5" [ User "hi"; System_update "note" ]);
  show_body "b-hold-model-35"
    (req "claude-3-5-sonnet" [ User "hi"; System_update "note" ]);
  show_body "b-hold-model-gpt5" (req "gpt-5" [ User "hi"; System_update "note" ]);
  show_body "b-hold-model-dot"
    (req "claude-opus-4.8" [ User "hi"; System_update "note" ]);
  show_body "b-hold-model-upper"
    (req "CLAUDE-OPUS-4-8" [ User "hi"; System_update "note" ]);
  show_body "b-hold-model-fable5"
    (req "claude-fable-5" [ User "hi"; System_update "note" ]);
  show_body "b-hold-wrapped-toolresult"
    (req "claude-sonnet-4-5"
       [
         User "go";
         Tool_result { id = "c1"; content = "done"; is_error = false };
         System_update "note";
       ]);
  show_body "b-hold-native-toolresult"
    (req "claude-opus-4-8"
       [
         User "go";
         Tool_result { id = "c1"; content = "done"; is_error = false };
         System_update "note";
       ]);
  show_body "b-hold-wrapped-usercontent"
    (req "claude-sonnet-4-5"
       [
         User_content [ part_text "look"; part_media (asset_bytes "i" "image/png") ];
         System_update "note";
       ]);
  (* body: raising paths *)
  show_body "b-raise-media"
    (req "m" [ User_content [ part_media (asset_bytes "s" "audio/mpeg") ] ]);
  show_body "b-raise-assistant-media"
    (req "m" [ Assistant_content [ part_media (asset_bytes "i" "image/png") ] ]);
  show_body "b-raise-hosted"
    (req "m"
       [
         Assistant_hosted
           { calls = []; results = [ ("x", "bash", j {|{}|}) ] };
       ]);
  show_body "b-raise-compaction"
    (req "m" [ Assistant_compaction { provider = "openai"; text = Some "s" } ]);
  show_body "b-raise-compaction-provider"
    {
      (req "m" [ Assistant_compaction { provider = "custom"; text = Some "s" } ])
      with
      provider = "custom";
    };
  (* parser sequences *)
  show_seq "s-happy"
    [
      {|{"type":"message_start","message":{"usage":{"input_tokens":10,"output_tokens":1}}}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":"th","signature":"sg0"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"thinking_delta","thinking":"ink"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"signature_delta","signature":"sg1"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"signature_delta","signature":"sg2"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"text","text":"Hel"}}|};
      {|{"type":"content_block_delta","index":1,"delta":{"type":"text_delta","text":"lo"}}|};
      {|{"type":"content_block_stop","index":1}|};
      {|{"type":"content_block_start","index":2,"content_block":{"type":"tool_use","id":"toolu_1","name":"search","input":{}}}|};
      {|{"type":"content_block_delta","index":2,"delta":{"type":"input_json_delta","partial_json":"{\"q\":"}}|};
      {|{"type":"content_block_delta","index":2,"delta":{"type":"input_json_delta","partial_json":"\"x\"}"}}|};
      {|{"type":"content_block_stop","index":2}|};
      {|{"type":"message_delta","delta":{"stop_reason":"tool_use"},"usage":{"output_tokens":25}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-tool-input-seeded"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t1","name":"f","input":{"a":1}}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-tool-input-seeded-nonobj"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t1","name":"f","input":[1,2]}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-tool-input-bad"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t1","name":"f"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"{bad"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-tool-input-ws"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t1","name":"f"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"  {\"a\": 1}  "}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-tool-missing-id"
    [
      {|{"type":"content_block_start","index":3,"content_block":{"type":"tool_use","name":"f"}}|};
    ];
  show_seq "s-server-tool"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"server_tool_use","id":"srv1","name":"web_search","input":{"query":"q"}}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"web_search_tool_result","tool_use_id":"srv1","content":[{"type":"web_search_result","url":"u"}]}}|};
    ];
  show_seq "s-server-result-error"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"code_execution_tool_result","tool_use_id":"c1","content":{"type":"code_execution_tool_result_error","error_code":"x"}}}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"web_fetch_tool_result","content":{"type":"web_fetch_tool_result_error"}}}|};
      {|{"type":"content_block_start","index":2,"content_block":{"type":"web_search_tool_result","tool_use_id":"s9"}}|};
    ];
  show_seq "s-redacted"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"redacted_thinking","data":"SECRET"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-compaction"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"compaction","content":"draft"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"compaction_delta","content":"final"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-compaction-null"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"compaction"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"compaction_delta","content":null}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-compaction-orphan-delta"
    [
      {|{"type":"content_block_delta","index":5,"delta":{"type":"compaction_delta","content":"x"}}|};
      {|{"type":"content_block_stop","index":5}|};
    ];
  show_seq "s-delta-before-start"
    [
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"early"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"thinking_delta","thinking":"early"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"{}"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-empty-deltas"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":""}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta"}}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"tool_use","id":"t","name":"f"}}|};
      {|{"type":"content_block_delta","index":1,"delta":{"type":"input_json_delta","partial_json":""}}|};
      {|{"type":"content_block_stop","index":1}|};
    ];
  show_seq "s-unknown-block"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"image","source":{}}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"x"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-stop-unknown-index"
    [ {|{"type":"content_block_stop","index":9}|} ];
  show_seq "s-message-stop-open"
    [
      {|{"type":"content_block_start","index":2,"content_block":{"type":"text","text":"a"}}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":"","signature":"s0"}}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"tool_use","id":"t1","name":"f","input":{"x":1}}}|};
      {|{"type":"content_block_start","index":3,"content_block":{"type":"compaction","content":"c"}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-finish-details"
    [
      {|{"type":"message_delta","delta":{"stop_reason":"refusal","stop_details":{"category":"cyber","explanation":"nope"}}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-finish-details-catonly"
    [
      {|{"type":"message_delta","delta":{"stop_reason":"max_tokens","stop_details":{"category":"len"}}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-finish-details-explonly"
    [
      {|{"type":"message_delta","delta":{"stop_reason":"end_turn","stop_details":{"explanation":"done"}}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-finish-no-reason"
    [
      {|{"type":"message_delta","delta":{},"usage":{"input_tokens":3}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-finish-unknown-reason"
    [
      {|{"type":"message_delta","delta":{"stop_reason":"weird"}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-after-stop"
    [
      {|{"type":"message_stop"}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":"late"}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-error-event"
    [ {|{"type":"error","error":{"type":"overloaded_error","message":"Overloaded"}}|} ];
  show_seq "s-error-untyped" [ {|{"error":{"type":"api_error","message":"boom"}}|} ];
  show_seq "s-error-untyped-null" [ {|{"error":null}|} ];
  show_seq "s-error-malformed" [ {|{"error":{"message":42}}|} ];
  show_seq "s-ping-message"
    [ {|{"type":"ping"}|}; {|{"type":"message","foo":1}|}; {|{"type":"unknown_type"}|} ];
  show_seq "s-bad-json" [ "{not json"; ""; "[1,2]"; "\"str\""; "42"; "null" ];
  show_seq "s-index-forms"
    [
      {|{"type":"content_block_start","content_block":{"type":"text","text":"noidx"}}|};
      {|{"type":"content_block_start","index":1.9,"content_block":{"type":"text","text":"floatidx"}}|};
      {|{"type":"content_block_delta","index":1,"delta":{"type":"text_delta","text":"!"}}|};
      {|{"type":"content_block_start","index":-2,"content_block":{"type":"text","text":"neg"}}|};
      {|{"type":"content_block_stop","index":-2}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"content_block_stop","index":1}|};
    ];
  show_seq "s-restart-block"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":"one"}}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t1","name":"f"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-signature-no-start"
    [
      {|{"type":"content_block_delta","index":0,"delta":{"type":"signature_delta","signature":"orphan"}}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":""}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-usage-merge"
    [
      {|{"type":"message_start","message":{"usage":{"input_tokens":100,"output_tokens":1,"cost":2.5}}}|};
      {|{"type":"message_delta","delta":{"stop_reason":"end_turn"},"usage":{"output_tokens":50}}|};
      {|{"type":"message_stop"}|};
    ];
  show_seq "s-message-start-no-message"
    [ {|{"type":"message_start"}|}; {|{"type":"message_stop"}|} ];
  show_seq "s-raw" ~include_raw:true
    [
      {|{"type":"ping"}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":"x"}}|};
      "not json at all";
      {|{"type":"error","error":{"type":"api_error","message":"boom"}}|};
    ];
  show_seq "s-metadata-key" ~metadata_key:"custom"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"thinking","thinking":"","signature":"sg"}}|};
      {|{"type":"content_block_stop","index":0}|};
      {|{"type":"content_block_start","index":1,"content_block":{"type":"compaction","content":"c"}}|};
      {|{"type":"content_block_stop","index":1}|};
    ];
  show_seq "s-thinking-delta-kind-mismatch"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"text","text":""}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"thinking_delta","thinking":"wrong kind"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  show_seq "s-tool-replace"
    [
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t1","name":"f"}}|};
      {|{"type":"content_block_delta","index":0,"delta":{"type":"input_json_delta","partial_json":"{\"a\""}}|};
      {|{"type":"content_block_start","index":0,"content_block":{"type":"tool_use","id":"t2","name":"g"}}|};
      {|{"type":"content_block_stop","index":0}|};
    ];
  (* parse_sse whole bodies *)
  let sse label ?metadata_key ?include_raw body =
    show_result label (parse_sse ?metadata_key ?include_raw body)
  in
  sse "sse-basic"
    "event: message_start\ndata: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":5}}}\n\nevent: content_block_start\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"hi\"}}\n\nevent: message_stop\ndata: {\"type\":\"message_stop\"}\n\n";
  sse "sse-filtered-event"
    "event: unknown_event\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"hi\"}}\n\nevent: message_stop\ndata: {\"type\":\"message_stop\"}\n\n";
  sse "sse-filtered-raw" ~include_raw:true
    "event: unknown_event\ndata: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"hi\"}}\n\nevent: message_stop\ndata: {\"type\":\"message_stop\"}\n\n";
  sse "sse-done"
    "data: {\"type\":\"message_stop\"}\n\ndata: [DONE]\n\ndata: {\"type\":\"ping\"}\n\n";
  sse "sse-done-raw" ~include_raw:true
    "data: {\"type\":\"message_stop\"}\n\ndata: [DONE]\n\ndata: {\"type\":\"ping\"}\n\n";
  sse "sse-eof-discard"
    "data: {\"type\":\"message_stop\"}\n\ndata: {\"type\":\"ping\"}";
  sse "sse-crlf"
    "event: message_stop\r\ndata: {\"type\":\"message_stop\"}\r\n\r\n";
  sse "sse-multiline-data"
    "data: {\"type\":\"content_block_start\",\ndata: \"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"x\"}}\n\n";
  sse "sse-error-mid"
    "data: {\"type\":\"ping\"}\n\ndata: {\"type\":\"error\",\"error\":{\"type\":\"api_error\",\"message\":\"boom\"}}\n\ndata: {\"type\":\"message_stop\"}\n\n";
  sse "sse-terminal-sniff"
    "data: {\"type\":\"response.completed\"}\n\ndata: {\"type\":\"message_stop\"}\n\n";
  sse "sse-empty" "";
  sse "sse-only-comments" ": keepalive\n\n: another\n\n";
  sse "sse-bad-payload" "data: {oops\n\n";
  sse "sse-metadata" ~metadata_key:"mk"
    "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"redacted_thinking\",\"data\":\"D\"}}\n\n"
