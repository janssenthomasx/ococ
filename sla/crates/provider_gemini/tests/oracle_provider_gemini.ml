(* Differential oracle for provider_gemini: runs the real
   lib/provider_gemini.ml (with verbatim dependency surfaces in
   oracle_src) and prints one canonical line per case; the SLA
   harness mirrors it. Generated tool ids embed
   Unix.gettimeofday, so they are masked to tool_T_<n>. *)

open Provider_gemini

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

let mask_id id =
  let n = String.length id in
  if n > 5 && String.sub id 0 5 = "tool_" then
    match String.rindex_opt id '_' with
    | Some i when i > 5 ->
        let mid = String.sub id 5 (i - 5) in
        let digits s =
          let rec go k =
            k = String.length s
            || (s.[k] >= '0' && s.[k] <= '9' && go (k + 1))
          in
          String.length s > 0 && go 0
        in
        if digits mid then "tool_T_" ^ String.sub id (i + 1) (n - i - 1)
        else id
    | _ -> id
  else id

let show_native = function
  | None -> "-"
  | Some fields -> json_s (Message.Object fields)

let show_event = function
  | Turn.Text_start { id; native } ->
      Printf.sprintf "text-start|%s|%s" (esc (mask_id id)) (show_native native)
  | Turn.Text_delta { id; text; native } ->
      Printf.sprintf "text-delta|%s|%s|%s" (esc (mask_id id)) (esc text)
        (show_native native)
  | Turn.Text_end { id; text; native } ->
      Printf.sprintf "text-end|%s|%s|%s" (esc (mask_id id)) (opt_str text)
        (show_native native)
  | Turn.Reasoning_start { id; native } ->
      Printf.sprintf "reasoning-start|%s|%s" (esc (mask_id id))
        (show_native native)
  | Turn.Reasoning_delta { id; text; native } ->
      Printf.sprintf "reasoning-delta|%s|%s|%s" (esc (mask_id id)) (esc text)
        (show_native native)
  | Turn.Reasoning_end { id; text; native } ->
      Printf.sprintf "reasoning-end|%s|%s|%s" (esc (mask_id id))
        (opt_str text) (show_native native)
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      Printf.sprintf "tool-call|%s|%s|%s|%s|%s|%s" (esc (mask_id id))
        (esc name) (opt_str namespace) (json_s input)
        (match providerExecuted with
         | None -> "-"
         | Some b -> bool_s b)
        (show_native native)
  | Turn.Finish { finish; usage; native } ->
      Printf.sprintf "finish|%s|%s|%s|%s|%s"
        (Turn.finish_reason_to_string finish.reason)
        (opt_str finish.detail) (opt_str finish.raw) (opt_usage usage)
        (show_native native)
  | Turn.Raw value -> Printf.sprintf "raw|%s" (json_s value)
  | _ -> "other-event"

let show_result label = function
  | Ok events ->
      Printf.printf "%s ok %d\n" label (List.length events);
      List.iter (fun e -> Printf.printf "%s ev %s\n" label (show_event e)) events
  | Error e -> Printf.printf "%s error %s\n" label (show_error e)

let show_events label events =
  Printf.printf "%s events %d\n" label (List.length events);
  List.iter (fun e -> Printf.printf "%s ev %s\n" label (show_event e)) events

let show_body label request =
  match (try Ok (body request) with Failure msg -> Error msg) with
  | Ok value -> Printf.printf "%s body %s\n" label (json_s value)
  | Error msg -> Printf.printf "%s raised %s\n" label (esc msg)

let tool name description schema =
  Provider_openai.make_tool ~name ~description ~input_schema:(j schema) ()

let asset_bytes data media_type : Ai_core.Media.asset =
  {
    Ai_core.Media.source =
      Ai_core.Media.Bytes { data; media_type };
    media_type;
  }

let asset_base64 data media_type : Ai_core.Media.asset =
  {
    Ai_core.Media.source =
      Ai_core.Media.Base64 { data; media_type };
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

let part_media asset =
  Ai_core.Content_part.Media { asset; filename = None; native = None }

let assistant ?(text = "") ?text_signature ?reasoning ?reasoning_signature
    ?(tool_calls = []) () =
  Assistant { text; text_signature; reasoning; reasoning_signature; tool_calls }

let call ?signature id name input : tool_call =
  { id; name; input = j input; signature }

let req model messages = default_request ~provider:"google" ~model messages

let () =
  Printf.printf "adapter %s\n" adapter;
  Printf.printf "api_name %s\n" api_name;
  Printf.printf "default_base_url %s\n" default_base_url;
  Printf.printf "skip %s\n" skip_thought_signature_validator;
  Printf.printf "min_budget %d\n" min_thinking_budget;
  Printf.printf "native_keys %s\n" (String.concat "," native_keys);
  List.iter
    (fun model -> Printf.printf "path %s %s\n" (esc model) (esc (path model)))
    [ "gemini-2.5-flash"; ""; "a/b c"; "gemini-3-pro-preview" ];
  let models =
    [
      "gemini-2.5-flash"; "gemini-2.5"; "gemini-2-5-pro"; "GEMINI-2.5-FLASH";
      "x-gemini-2.5"; "gemini-2.50"; "gemini-25-flash"; "gemini-2.5x";
      "gemini-3-flash"; "gemini-1.5-pro"; "gemini-2.0-flash"; "gemini-10-x";
      "gemini-live-2.5-flash"; "gemini-live-3"; "gemini-"; "gemini-x";
      "gemma-3-27b"; "models/gemini-2.5-flash"; "gemini-02-flash";
      "gemini-2"; "gemini-3"; "other"; ""; "gemini-2.5.1"; "a gemini-2-5 b";
      "gemini-live-"; "gemini-999999999999999999999-x";
    ]
  in
  List.iter
    (fun model ->
      Printf.printf "model %s legacy=%s omits=%s\n" (esc model)
        (bool_s (routes_legacy_tool_media model))
        (bool_s (omits_function_call_ids model)))
    models;
  List.iter
    (fun text ->
      Printf.printf "escape %s -> %s | %s\n" (esc text)
        (esc (escape_system_update_text text))
        (esc (wrap_system_update text)))
    [ ""; "plain"; "a<b>&c"; "<<>>&amp;"; "line1\nline2 <tag>" ];
  List.iter
    (fun (budget, max_tokens) ->
      Printf.printf "fit %d %s -> %d\n" budget (opt_int max_tokens)
        (fit_thinking_budget budget max_tokens))
    [
      (1024, None); (1024, Some 4096); (1024, Some 2048); (1024, Some 2047);
      (128, Some 100); (512, Some 100); (10000, Some 1000); (0, Some 0);
      (-5, Some 100); (513, Some 1024); (512, Some 1024); (2048, Some 4097);
    ];
  Printf.printf "text_part %s\n" (json_s (text_part "hello"));
  Printf.printf "text_part_sig %s\n" (json_s (text_part ~signature:"sig1" "hello"));
  Printf.printf "lower_tool %s\n"
    (json_s (lower_tool (tool "search" "Search the web" "{\"type\":\"object\"}")));
  List.iter
    (fun (label, choice) ->
      Printf.printf "tool_config %s %s\n" label (json_s (lower_tool_config choice)))
    [
      ("auto", Auto); ("none", None_choice); ("required", Required);
      ("function", Function "search"); ("function-empty", Function "");
    ];
  let all_bytes = String.init 256 Char.chr in
  let media_cases =
    [
      ("bytes-png", asset_bytes "\x89PNG\r\n\x1a\nabc" "image/png");
      ("bytes-all", asset_bytes all_bytes "application/octet-stream");
      ("bytes-empty", asset_bytes "" "image/png");
      ("bytes-upper", asset_bytes "xy" "IMAGE/PNG");
      ("base64", asset_base64 "aGVsbG8=" "image/jpeg");
      ("base64-upper", asset_base64 "aGVsbG8=" "Image/JPEG");
      ("url-video-http", asset_url "http://x.test/v.mp4" "video/mp4");
      ("url-video-https-upper", asset_url "HTTPS://x.test/v.mp4" "video/mp4");
      ("url-video-gs", asset_url "gs://bucket/v.mp4" "video/mp4");
      ("url-video-ftp", asset_url "ftp://x.test/v.mp4" "video/mp4");
      ("url-image", asset_url "https://x.test/i.png" "image/png");
      ("url-video-upper-type", asset_url "https://x.test/v.mp4" "VIDEO/MP4");
      ("ref-google", asset_ref "google" "files/abc" "video/mp4");
      ("ref-google-image", asset_ref "google" "files/abc" "image/png");
      ("ref-other", asset_ref "openai" "file-1" "image/png");
    ]
  in
  List.iter
    (fun (label, asset) ->
      match (try Ok (media_part asset) with Failure msg -> Error msg) with
      | Ok value -> Printf.printf "media %s %s\n" label (json_s value)
      | Error msg -> Printf.printf "media %s raised %s\n" label (esc msg))
    media_cases;
  Printf.printf "content_part_text %s\n"
    (json_s (lower_content_part (part_text "hi <there>")));
  Printf.printf "content_part_media %s\n"
    (json_s (lower_content_part (part_media (asset_base64 "AA==" "image/png"))))

let body_cases () =
  show_body "b-empty" (req "gemini-3-flash" []);
  show_body "b-user" (req "gemini-3-flash" [ User "hello" ]);
  show_body "b-system-user"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      system = [ "You are helpful."; "Be terse." ];
    };
  show_body "b-sysupdate-first"
    (req "gemini-3-flash" [ System "mode <on> & ready"; User "hi" ]);
  show_body "b-sysupdate-merge"
    (req "gemini-3-flash" [ User "hi"; System "update"; User "again" ]);
  show_body "b-sysupdate-after-tool"
    (req "gemini-3-flash"
       [
         Tool_result { id = "c1"; name = "search"; content = "found" };
         System "update";
       ]);
  show_body "b-assistant-plain"
    (req "gemini-3-flash" [ User "hi"; assistant ~text:"hello" () ]);
  show_body "b-assistant-empty" (req "gemini-3-flash" [ assistant () ]);
  show_body "b-assistant-reasoning"
    (req "gemini-3-flash"
       [
         assistant ~text:"answer" ~text_signature:"tsig"
           ~reasoning:"thinking" ~reasoning_signature:"rsig" ();
       ]);
  show_body "b-assistant-reasoning-only"
    (req "gemini-3-flash" [ assistant ~reasoning:"thinking" () ]);
  show_body "b-calls-unsigned"
    (req "gemini-3-flash"
       [
         assistant
           ~tool_calls:
             [ call "c1" "search" "{\"q\":\"x\"}"; call "c2" "fetch" "{}" ]
           ();
       ]);
  show_body "b-calls-signed-first"
    (req "gemini-3-flash"
       [
         assistant
           ~tool_calls:
             [
               call ~signature:"sig1" "c1" "search" "{}";
               call "c2" "fetch" "{}";
               call "c3" "fetch" "{}";
             ]
           ();
       ]);
  show_body "b-calls-signed-second"
    (req "gemini-3-flash"
       [
         assistant
           ~tool_calls:
             [
               call "c1" "search" "{}";
               call ~signature:"sig2" "c2" "fetch" "{}";
               call "c3" "fetch" "{}";
             ]
           ();
       ]);
  show_body "b-calls-omit-ids"
    (req "gemini-2.5-flash"
       [ assistant ~tool_calls:[ call "c1" "search" "{}" ] () ]);
  show_body "b-tool-results-merge"
    (req "gemini-3-flash"
       [
         Tool_result { id = "c1"; name = "search"; content = "one" };
         Tool_result { id = "c2"; name = "fetch"; content = "two" };
         User "next";
         Tool_result { id = "c3"; name = "fetch"; content = "three" };
       ]);
  show_body "b-user-content"
    (req "gemini-3-flash"
       [
         User_content
           [
             part_text "look";
             part_media (asset_base64 "AA==" "image/png");
             part_media (asset_url "https://x.test/v.mp4" "video/mp4");
           ];
       ]);
  show_body "b-assistant-content"
    (req "gemini-3-flash"
       [
         Assistant_content
           [ part_text "generated"; part_media (asset_bytes "zz" "image/png") ];
       ]);
  show_body "b-tool-content-nested"
    (req "gemini-3-flash"
       [
         Tool_result_content
           {
             id = "c1";
             name = "shot";
             content =
               [
                 part_text "done";
                 part_media (asset_base64 "AA==" "image/png");
                 part_text "note";
               ];
           };
       ]);
  show_body "b-tool-content-legacy"
    (req "gemini-2.5-flash"
       [
         Tool_result_content
           {
             id = "c1";
             name = "shot";
             content =
               [ part_text "done"; part_media (asset_base64 "AA==" "image/png") ];
           };
         User "after";
       ]);
  show_body "b-tool-content-filedata"
    (req "gemini-3-flash"
       [
         Tool_result_content
           {
             id = "c1";
             name = "clip";
             content =
               [
                 part_media (asset_url "https://x.test/v.mp4" "video/mp4");
                 part_media (asset_base64 "AA==" "image/png");
               ];
           };
         Tool_result { id = "c2"; name = "fetch"; content = "two" };
         assistant ~text:"ok" ();
       ]);
  show_body "b-tool-content-pending-order"
    (req "gemini-2.5-flash"
       [
         Tool_result_content
           {
             id = "c1";
             name = "a";
             content = [ part_media (asset_base64 "QQ==" "image/png") ];
           };
         Tool_result_content
           {
             id = "c2";
             name = "b";
             content = [ part_media (asset_base64 "Qg==" "image/png") ];
           };
       ]);
  show_body "b-tool-content-raised"
    (req "gemini-3-flash"
       [
         Tool_result_content
           {
             id = "c1";
             name = "a";
             content = [ part_media (asset_url "https://x.test/i.png" "image/png") ];
           };
       ]);
  show_body "b-tools"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      tools =
        [
          tool "search" "Search" "{\"type\":\"object\",\"properties\":{}}";
          tool "fetch" "Fetch" "{\"type\":\"object\"}";
        ];
      tool_choice = Some (Function "search");
    };
  show_body "b-tools-no-choice"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      tools = [ tool "search" "Search" "{}" ];
    };
  show_body "b-choice-no-tools"
    { (req "gemini-3-flash" [ User "hi" ]) with tool_choice = Some Required };
  show_body "b-generation"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      max_tokens = Some 1024;
      temperature = Some 0.7;
      top_p = Some 0.95;
      top_k = Some 40;
      frequency_penalty = Some 0.1;
      presence_penalty = Some (-0.2);
      seed = Some 42;
      stop = Some [ "END"; "STOP" ];
    };
  show_body "b-generation-empty-stop"
    { (req "gemini-3-flash" [ User "hi" ]) with stop = Some [] };
  show_body "b-thinking"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      max_tokens = Some 1000;
      options =
        {
          default_options with
          thinking_config =
            Some
              {
                thinking_budget = Some 8192;
                include_thoughts = None;
                thinking_level = Some "high";
              };
        };
    };
  show_body "b-thinking-no-budget"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      options =
        {
          default_options with
          thinking_config =
            Some
              {
                thinking_budget = None;
                include_thoughts = Some false;
                thinking_level = None;
              };
        };
    };
  show_body "b-options-full"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      options =
        {
          cached_content = Some "cachedContents/abc";
          safety_settings = Some (j "[{\"category\":\"HARM\",\"threshold\":\"BLOCK\"}]");
          service_tier = Some "flex";
          thinking_config = None;
          labels = [ ("team", "core"); ("env", "test") ];
          continuation_token = Some "tok-1";
        };
    };
  show_body "b-labels-dup"
    {
      (req "gemini-3-flash" [ User "hi" ]) with
      options = { default_options with labels = [ ("a", "1"); ("a", "2") ] };
    }

let () = body_cases ()

let error_cases () =
  let show label json =
    Printf.printf "%s %s\n" label (show_error (error_of_event (j json)))
  in
  show "e-basic"
    "{\"error\":{\"code\":400,\"message\":\"API key not valid\",\"status\":\"INVALID_ARGUMENT\"}}";
  show "e-rate"
    "{\"error\":{\"code\":429,\"message\":\"Quota exceeded for quota metric\",\"status\":\"RESOURCE_EXHAUSTED\"}}";
  show "e-auth"
    "{\"error\":{\"code\":403,\"message\":\"Permission denied\",\"status\":\"PERMISSION_DENIED\"}}";
  show "e-server"
    "{\"error\":{\"code\":500,\"message\":\"Internal error encountered\",\"status\":\"INTERNAL\"}}";
  show "e-no-message" "{\"error\":{\"code\":404,\"status\":\"NOT_FOUND\"}}";
  show "e-empty-message"
    "{\"error\":{\"code\":400,\"message\":\"\",\"status\":\"INVALID_ARGUMENT\"}}";
  show "e-no-error" "{\"candidates\":[]}";
  show "e-error-string" "{\"error\":\"boom\"}";
  show "e-error-null" "{\"error\":null}";
  show "e-code-float"
    "{\"error\":{\"code\":429.9,\"message\":\"slow down\",\"status\":\"RESOURCE_EXHAUSTED\"}}";
  show "e-code-string"
    "{\"error\":{\"code\":\"429\",\"message\":\"slow down\"}}";
  Printf.printf "e-raw %s\n"
    (show_error
       (error_of_event ~raw:"RAW-BODY"
          (j "{\"error\":{\"code\":503,\"message\":\"unavailable\"}}")));
  let classify_case label message status code raw_body url headers retry cause =
    Printf.printf "%s %s\n" label
      (show_error
         (classify ~message ?status ?code ?raw_body ?url ?headers
            ?retry_after_ms:retry ?cause ()))
  in
  classify_case "c-plain" "something broke" None None None None None None None;
  classify_case "c-429" "rate limit exceeded" (Some 429) None None None None
    (Some 1500) None;
  classify_case "c-401" "unauthorized" (Some 401) (Some "auth_code") None None
    None None None;
  classify_case "c-raw-code" "failure" (Some 400) (Some "fallback")
    (Some "{\"error\":{\"code\":\"context_length_exceeded\"}}") None None None
    None;
  classify_case "c-http" "failure" (Some 503) None (Some "body text")
    (Some "https://x.test/v1")
    (Some [ ("X-Should-Retry", "true"); ("Content-Type", "application/json") ])
    (Some 2000) (Some "cause-x");
  classify_case "c-headers-no-status" "failure" None None None
    (Some "https://x.test") (Some [ ("a", "b") ]) None None;
  classify_case "c-quota-text" "You exceeded your current quota" (Some 429)
    None None None None (Some 60000) None;
  classify_case "c-content" "content policy violation" (Some 400) None None
    None None None None;
  classify_case "c-overflow" "maximum context length exceeded" None None None
    None None None None;
  classify_case "c-thinking-sig" "thinking signature is invalid" (Some 400)
    None None None None None None

let finish_cases () =
  Printf.printf "filter_reasons %s\n"
    (String.concat "," content_filter_reasons);
  Printf.printf "recoverable %s\n"
    (String.concat "," recoverable_finish_reasons);
  Printf.printf "error_reasons %s\n" (String.concat "," error_finish_reasons);
  let reasons =
    [
      None; Some "STOP"; Some "MAX_TOKENS"; Some "SAFETY"; Some "RECITATION";
      Some "IMAGE_SAFETY"; Some "BLOCKLIST"; Some "PROHIBITED_CONTENT";
      Some "SPII"; Some "MODEL_ARMOR"; Some "IMAGE_PROHIBITED_CONTENT";
      Some "IMAGE_RECITATION"; Some "LANGUAGE";
      Some "MALFORMED_RESPONSE"; Some "MALFORMED_FUNCTION_CALL";
      Some "UNEXPECTED_TOOL_CALL"; Some "NO_IMAGE"; Some "TOO_MANY_TOOL_CALLS";
      Some "MISSING_THOUGHT_SIGNATURE"; Some "FINISH_REASON_UNSPECIFIED";
      Some "OTHER"; Some "";
    ]
  in
  List.iter
    (fun reason ->
      Printf.printf "finish %s tools=%s plain=%s filtered=%s terminal=%s\n"
        (opt_str reason)
        (Turn.finish_reason_to_string (map_finish_reason reason true))
        (Turn.finish_reason_to_string (map_finish_reason reason false))
        (bool_s (content_filtered reason))
        (opt_str (terminal_finish_reason reason)))
    reasons

let usage_cases () =
  let show label json =
    Printf.printf "%s %s\n" label
      (opt_usage (map_usage (Option.map j json)))
  in
  show "u-none" None;
  show "u-null" (Some "null");
  show "u-empty" (Some "{}");
  show "u-basic"
    (Some
       "{\"promptTokenCount\":100,\"candidatesTokenCount\":50,\"totalTokenCount\":150}");
  show "u-cached-thoughts"
    (Some
       "{\"promptTokenCount\":100,\"cachedContentTokenCount\":30,\"toolUsePromptTokenCount\":10,\"candidatesTokenCount\":50,\"thoughtsTokenCount\":20}");
  show "u-cached-over"
    (Some "{\"promptTokenCount\":10,\"cachedContentTokenCount\":30}");
  show "u-no-total"
    (Some "{\"promptTokenCount\":10,\"candidatesTokenCount\":5}");
  show "u-thoughts-only" (Some "{\"thoughtsTokenCount\":7}");
  show "u-cost"
    (Some "{\"promptTokenCount\":10,\"candidatesTokenCount\":5,\"cost\":0.25}");
  show "u-cost-negative"
    (Some "{\"promptTokenCount\":10,\"candidatesTokenCount\":5,\"cost\":-1}");
  show "u-cost-string"
    (Some "{\"promptTokenCount\":10,\"candidatesTokenCount\":5,\"cost\":\"1\"}");
  show "u-floats"
    (Some
       "{\"promptTokenCount\":10.5,\"candidatesTokenCount\":2.25,\"totalTokenCount\":12.75}");
  show "u-nonobject" (Some "[1,2]");
  show "u-string" (Some "\"usage\"");
  let continued label jsons =
    Printf.printf "%s %s\n" label
      (opt_usage (map_continued_usage (List.map j jsons)))
  in
  continued "uc-empty" [];
  continued "uc-one"
    [ "{\"promptTokenCount\":100,\"candidatesTokenCount\":50,\"totalTokenCount\":999}" ];
  continued "uc-two"
    [
      "{\"promptTokenCount\":100,\"cachedContentTokenCount\":10,\"candidatesTokenCount\":50,\"thoughtsTokenCount\":5,\"cost\":0.1}";
      "{\"promptTokenCount\":200,\"candidatesTokenCount\":30,\"thoughtsTokenCount\":2,\"cost\":0.2}";
    ];
  continued "uc-empty-first"
    [ "{}"; "{\"promptTokenCount\":5,\"candidatesTokenCount\":3}" ];
  let sums =
    [
      []; [ None ]; [ Some 1.5 ]; [ Some 1.5; None; Some 2.25 ];
      [ Some 0. ]; [ None; None ];
    ]
  in
  List.iteri
    (fun i values ->
      Printf.printf "sum %d %s\n" i (opt_float (sum_tokens values)))
    sums

let json_cases () =
  let values =
    [
      Message.Null;
      Message.Bool true;
      Message.Bool false;
      Message.Int 0;
      Message.Int (-4611686018427387904);
      Message.Float 1.0;
      Message.Float (-0.0);
      Message.Float 0.5;
      Message.Float 1e20;
      Message.Float infinity;
      Message.Float neg_infinity;
      Message.Float nan;
      Message.Float 123456789.0;
      Message.Float 1e15;
      Message.Float 0.1;
      Message.Float 2.5e-7;
      Message.Float 9007199254740992.0;
      Message.Float 123.456;
      Message.String "plain";
      Message.String "quote\" back\\ slash/";
      Message.String "ctrl\x01\x08\x0c\n\r\t\x1f";
      Message.String "utf8 \xc3\xa9\xe4\xb8\xad";
      Message.Array [ Message.Int 1; Message.String "x"; Message.Null ];
      Message.Object [ ("a", Message.Int 1); ("b", Message.Array []) ];
      Message.Object [];
      Message.Array [];
    ]
  in
  List.iteri
    (fun i value -> Printf.printf "json %d %s\n" i (json_s value))
    values;
  let payloads =
    [
      "{}"; "[]"; "null"; "true"; "false"; "123"; "-0"; "1.50"; "1e3";
      "1E+3"; "1.e5"; "-.5"; "1e999"; "4611686018427387903";
      "4611686018427387904"; "\"text\""; "\"a\\nb\\u0041\"";
      "\"\\ud83d\\ude00\""; "\"\\ud83dx\""; "\"\\ude00\""; "\"\\u00e9\"";
      "\"\\u004\""; "\"bad\\q\""; "{\"a\":1,\"a\":2}"; "{\"a\":[1,2,]}";
      "[1 2]"; "{\"a\" 1}"; "{a:1}"; "tru"; "truex"; "01"; "1_0"; "0x10";
      "  { \"a\" : 1 }  "; ""; "   "; "\"unterminated"; "[[]]"; "{\"\":null}";
      "1+2"; "-"; "+1"; ".5"; "\"\\ud83d\\u0041\""; "\"\\ud83d\\ude0\"";
    ]
  in
  List.iter
    (fun payload ->
      Printf.printf "parse %s -> %s\n" (esc payload)
        (match Stream.Json.parse_opt payload with
         | None -> "none"
         | Some value -> json_s value))
    payloads

let () =
  error_cases ();
  finish_cases ();
  usage_cases ();
  json_cases ()

let parser_state label (p : parser) =
  Printf.printf
    "%s state finished=%s tools=%s finish=%s next_r=%d next_t=%d gen=%d\n"
    label (bool_s p.finished) (bool_s p.has_tool_calls)
    (opt_str p.finish_reason) p.next_reasoning_id p.next_text_id
    p.generated_ids

let step_case label ?metadata_key ?route ?include_raw payloads =
  let p = create_parser ?metadata_key ?route ?include_raw () in
  List.iteri
    (fun i payload ->
      show_result (Printf.sprintf "%s step%d" label i) (step p payload))
    payloads;
  show_events (label ^ " finish") (finish_events p);
  parser_state label p

let parser_cases () =
  step_case "p-text"
    [
      "{\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"Hel\"}]}}]}";
      "{\"candidates\":[{\"content\":{\"role\":\"model\",\"parts\":[{\"text\":\"lo\"}]},\"finishReason\":\"STOP\"}],\"usageMetadata\":{\"promptTokenCount\":10,\"candidatesTokenCount\":2}}";
    ];
  step_case "p-reasoning-text"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"think\",\"thought\":true,\"thoughtSignature\":\"rs1\"},{\"text\":\"more\",\"thought\":true}]}}]}";
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"answer\",\"thoughtSignature\":\"ts1\"}]},\"finishReason\":\"STOP\"}]}";
    ];
  step_case "p-text-then-reasoning"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"a\"},{\"text\":\"t\",\"thought\":true},{\"text\":\"b\"}]}}]}";
    ];
  step_case "p-tool-calls"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"checking\"},{\"functionCall\":{\"id\":\"c1\",\"name\":\"search\",\"args\":{\"q\":\"x\"}},\"thoughtSignature\":\"sig1\"},{\"functionCall\":{\"name\":\"fetch\"}},{\"functionCall\":{\"id\":\"c1\",\"name\":\"search\",\"args\":{}}}]},\"finishReason\":\"STOP\"}]}";
    ];
  step_case "p-tool-empty-name"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"},{\"functionCall\":{\"args\":{}}}]}}]}";
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"again\"}]},\"finishReason\":\"STOP\"}]}";
    ];
  step_case "p-inline"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"inlineData\":{\"mimeType\":\"image/png\",\"data\":\"AA==\"}},{\"text\":\"done\"}]}}]}";
    ];
  step_case "p-unknown-parts"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"executableCode\":{\"code\":\"x\"}},{\"functionResponse\":{\"name\":\"f\"}},{\"text\":\"\"},{\"thought\":true},{\"text\":\"real\"}]}}]}";
    ];
  step_case "p-no-candidate"
    [ "{}"; "{\"candidates\":[]}"; "{\"candidates\":\"nope\"}";
      "{\"candidates\":[{\"finishReason\":\"MAX_TOKENS\"}]}" ];
  step_case "p-role"
    [
      "{\"candidates\":[{\"content\":{\"role\":\"user\",\"parts\":[{\"text\":\"u\"}]}}]}";
      "{\"candidates\":[{\"content\":{\"role\":\"system\",\"parts\":[{\"text\":\"s\"}]}}]}";
    ];
  step_case "p-error-object"
    [
      "{\"error\":{\"code\":429,\"message\":\"Quota exceeded\",\"status\":\"RESOURCE_EXHAUSTED\"}}";
    ];
  step_case "p-error-string" [ "{\"error\":\"boom\"}" ];
  step_case "p-error-null" [ "{\"error\":null}" ];
  step_case "p-error-number" [ "{\"error\":42}" ];
  step_case "p-invalid-json" [ "not json"; "{\"candidates\":[}" ];
  step_case "p-finish-error-recoverable"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]},\"finishReason\":\"MALFORMED_FUNCTION_CALL\"}]}";
    ];
  step_case "p-finish-error-hard"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]},\"finishReason\":\"MISSING_THOUGHT_SIGNATURE\"}]}";
    ];
  step_case "p-finish-safety"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]},\"finishReason\":\"SAFETY\"}]}";
    ];
  step_case "p-prompt-feedback"
    [
      "{\"promptFeedback\":{\"blockReason\":\"SAFETY\",\"safetyRatings\":[]}}";
    ];
  step_case "p-prompt-feedback-then-stop"
    [
      "{\"promptFeedback\":{\"blockReason\":\"SAFETY\"}}";
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]},\"finishReason\":\"STOP\"}]}";
    ];
  step_case "p-feedback-null-keeps"
    [
      "{\"promptFeedback\":{\"blockReason\":\"BLOCKLIST\"}}";
      "{\"promptFeedback\":null,\"usageMetadata\":null}";
    ];
  step_case "p-usage-only"
    [ "{\"usageMetadata\":{\"promptTokenCount\":5,\"candidatesTokenCount\":1}}" ];
  step_case "p-unspecified"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]},\"finishReason\":\"FINISH_REASON_UNSPECIFIED\"}]}";
    ];
  step_case "p-include-raw" ~include_raw:true
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]}}]}";
      "not-json-frame";
    ];
  step_case "p-custom-keys" ~metadata_key:"vertex" ~route:"vertex/generate"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\",\"thoughtSignature\":\"s1\"}]},\"finishReason\":\"STOP\"}]}";
      "garbage";
    ];
  step_case "p-dup-keys"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"first\",\"text\":\"second\"}]}}],\"candidates\":[]}";
    ];
  step_case "p-numbers" ~include_raw:true
    [ "{\"x\":1.e5,\"y\":1e999,\"z\":-0,\"w\":4611686018427387904,\"v\":1.50}" ];
  step_case "p-unicode"
    [
      "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"\\ud83d\\ude00\\u00e9\"}]}}]}";
    ];
  (* continued usage across next_request *)
  let p = create_parser () in
  show_result "p-continued step0"
    (step p
       "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"a\"}]}}],\"usageMetadata\":{\"promptTokenCount\":100,\"candidatesTokenCount\":10,\"cost\":0.1}}");
  show_events "p-continued next" (next_request p);
  show_result "p-continued step1"
    (step p
       "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"b\"}]},\"finishReason\":\"STOP\"}],\"usageMetadata\":{\"promptTokenCount\":150,\"candidatesTokenCount\":5,\"cost\":0.2}}");
  show_events "p-continued finish" (finish_events p);
  parser_state "p-continued" p;
  (* finish with nothing, twice *)
  let p2 = create_parser () in
  show_events "p-empty finish1" (finish_events p2);
  show_result "p-empty step"
    (step p2 "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"x\"}]}}]}");
  show_events "p-empty finish2" (finish_events p2);
  show_events "p-empty finish3" (finish_events p2)

let sse_cases () =
  let show label body =
    Printf.printf "%s payloads %s\n" label
      (String.concat " ;; "
         (List.map esc
            (try Stream.parse_all body
             with Stream.Framing_error msg -> [ "RAISED:" ^ msg ])))
  in
  show "sse-basic" "data: {\"a\":1}\n\ndata: {\"b\":2}\n\n";
  show "sse-crlf" "data: one\r\n\r\ndata: two\r\n\r\n";
  show "sse-cr" "data: one\r\rdata: two\r\r";
  show "sse-comment" ": keepalive\ndata: x\n\n: another\n\ndata: y\n\n";
  show "sse-multiline" "data: line1\ndata: line2\n\n";
  show "sse-fields" "event: message\nid: 7\nretry: 100\ndata: x\n\n";
  show "sse-event-name" "event: update\ndata: x\n\n";
  show "sse-no-space" "data:x\n\ndata:  y\n\ndata:\tz\n\n";
  show "sse-field-only" "data\n\nevent\n\ndata: x\n\n";
  show "sse-drops" "data: [DONE]\n\ndata: null\n\ndata: : keepalive\n\ndata:\n\ndata: real\n\n";
  show "sse-partial" "data: complete\n\ndata: partial\n";
  show "sse-partial-nolf" "data: complete\n\ndata: partial";
  show "sse-trailing-cr" "data: x\r";
  show "sse-bom" "\xef\xbb\xbfdata: x\n\n";
  show "sse-bom-partial" "\xef\xbb";
  show "sse-empty" "";
  show "sse-blank-lines" "\n\n\n";
  show "sse-terminal-error"
    "data: {\"candidates\":[]}\n\ndata: {\"error\":{\"code\":500,\"message\":\"x\"}}\n\ndata: {\"candidates\":[1]}\n\n";
  show "sse-terminal-completed"
    "data: {\"type\":\"response.completed\"}\n\ndata: {\"type\":\"response.output_text.delta\"}\n\n";
  show "sse-terminal-message-end"
    "data: {\"type\":\"message-end\"}\n\ndata: {\"type\":\"x\"}\n\n";
  show "sse-interaction-continuation"
    "data: {\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}\n\ndata: {\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"done\"}}\n\ndata: {\"x\":1}\n\n";
  show "sse-done-in-json" "data: {\"type\":\"error\"}\n\ndata: after\n\n";
  let terminals =
    [
      "[DONE]"; "{\"type\":\"error\"}"; "{\"type\":\"response.failed\"}";
      "{\"type\":\"message-end\"}";
      "{\"event_type\":\"interaction.completed\"}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}";
      "{\"type\":\"response.output_text.delta\"}"; "plain"; "{\"error\":{}}";
      "{\"type\":\"error\",\"x\":\"\\\"response.completed\\\"\"}";
    ]
  in
  List.iter
    (fun payload ->
      Printf.printf "terminal %s %s\n" (esc payload)
        (bool_s (Stream.default_terminal payload)))
    terminals;
  let show_sse label ?metadata_key ?route ?include_raw body =
    show_result label (parse_sse ?metadata_key ?route ?include_raw body)
  in
  show_sse "ps-basic"
    "data: {\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"hi\"}]},\"finishReason\":\"STOP\"}],\"usageMetadata\":{\"promptTokenCount\":3,\"candidatesTokenCount\":1}}\n\n";
  show_sse "ps-multi"
    "data: {\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"a\",\"thought\":true}]}}]}\n\ndata: {\"candidates\":[{\"content\":{\"parts\":[{\"functionCall\":{\"name\":\"f\",\"args\":{}}}]},\"finishReason\":\"STOP\"}]}\n\n";
  show_sse "ps-error-mid"
    "data: {\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"a\"}]}}]}\n\ndata: {\"error\":\"boom\"}\n\ndata: {\"candidates\":[]}\n\n";
  show_sse "ps-raw" ~include_raw:true
    "data: {\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"a\"}]}}]}\n\n";
  show_sse "ps-empty" "";
  show_sse "ps-done-only" "data: [DONE]\n\n";
  show_sse "ps-custom" ~metadata_key:"vertex" ~route:"vertex/generate"
    "data: {\"promptFeedback\":{\"blockReason\":\"SAFETY\"}}\n\n"

let () =
  parser_cases ();
  sse_cases ()
