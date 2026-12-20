(* Differential oracle for provider_mistral: runs the real
   lib/provider_mistral.ml (with mirror stubs for its unported
   dependencies) and prints the same canonical lines as
   provider_mistral_harness.sla. *)

module M = Provider_mistral

let line s = print_endline s
let case label = line ("== " ^ label)

let esc s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 34 then Buffer.add_string buf "\\\""
      else if b = 92 then Buffer.add_string buf "\\\\"
      else if b = 10 then Buffer.add_string buf "\\n"
      else if b = 13 then Buffer.add_string buf "\\r"
      else if b = 9 then Buffer.add_string buf "\\t"
      else if b < 32 || b >= 127 then
        Buffer.add_string buf (Printf.sprintf "\\%03d" b)
      else Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let hex16 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let rec show_json = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f -> "F" ^ hex16 f
  | Message.String s -> esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map show_json items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ show_json v) fields)
      ^ "}"

let opt_str = function Some s -> esc s | None -> "-"
let opt_i64 = function Some i -> string_of_int i | None -> "-"
let opt_f64 = function Some f -> "F" ^ hex16 f | None -> "-"
let bool_s b = if b then "true" else "false"

let show_http = function
  | None -> "-"
  | Some (h : Provider_error.http_context) ->
      "http(" ^ esc h.url ^ "," ^ string_of_int h.status ^ ",["
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) h.headers)
      ^ "])"

let show_error (e : Provider_openai.error) =
  "ERR(msg=" ^ esc e.message ^ ",problem=" ^ esc e.problem ^ ",status="
  ^ opt_i64 e.status ^ ",code=" ^ opt_str e.code ^ ",retry="
  ^ opt_i64 e.retry_after_ms ^ ",body=" ^ opt_str e.body ^ ",http="
  ^ show_http e.http ^ ",cause=" ^ opt_str e.cause ^ ")"

let show_res_json = function
  | Ok j -> "OK " ^ show_json j
  | Error e -> show_error e

let show_res_list = function
  | Ok js -> "OK [" ^ String.concat "," (List.map show_json js) ^ "]"
  | Error e -> show_error e

let show_usage = function
  | None -> "-"
  | Some (u : Turn.usage) ->
      "usage(ctx=" ^ opt_f64 u.contextTokens ^ ",in=" ^ opt_f64 u.inputTokens
      ^ ",out=" ^ opt_f64 u.outputTokens ^ ",nc="
      ^ opt_f64 u.nonCachedInputTokens ^ ",cr="
      ^ opt_f64 u.cacheReadInputTokens ^ ",cw="
      ^ opt_f64 u.cacheWriteInputTokens ^ ",rsn=" ^ opt_f64 u.reasoningTokens
      ^ ",tot=" ^ opt_f64 u.totalTokens ^ ",cost=" ^ opt_f64 u.cost_usd
      ^ ",src=" ^ opt_str u.cost_source ^ ")"

let show_event = function
  | Turn.Text_start r -> "text-start(" ^ esc r.id ^ ")"
  | Turn.Text_delta r -> "text-delta(" ^ esc r.id ^ "," ^ esc r.text ^ ")"
  | Turn.Text_end r -> "text-end(" ^ esc r.id ^ "," ^ opt_str r.text ^ ")"
  | Turn.Reasoning_start r -> "reasoning-start(" ^ esc r.id ^ ")"
  | Turn.Reasoning_delta r ->
      "reasoning-delta(" ^ esc r.id ^ "," ^ esc r.text ^ ")"
  | Turn.Reasoning_end r ->
      let native =
        match r.native with
        | None -> "-"
        | Some fields -> show_json (Message.Object fields)
      in
      "reasoning-end(" ^ esc r.id ^ "," ^ opt_str r.text ^ "," ^ native ^ ")"
  | Turn.Tool_input_start r ->
      "tool-input-start(" ^ esc r.id ^ "," ^ esc r.name ^ ")"
  | Turn.Tool_input_delta r ->
      "tool-input-delta(" ^ esc r.id ^ "," ^ esc r.name ^ "," ^ esc r.text
      ^ ")"
  | Turn.Tool_input_end r ->
      "tool-input-end(" ^ esc r.id ^ "," ^ esc r.name ^ ")"
  | Turn.Tool_input_error r ->
      "tool-input-error(" ^ esc r.id ^ "," ^ esc r.name ^ "," ^ esc r.raw
      ^ ")"
  | Turn.Tool_call r ->
      "tool-call(" ^ esc r.id ^ "," ^ esc r.name ^ "," ^ show_json r.input
      ^ ")"
  | Turn.Finish r ->
      "finish("
      ^ Turn.finish_reason_to_string r.finish.reason
      ^ "," ^ opt_str r.finish.raw ^ "," ^ opt_str r.finish.detail ^ ","
      ^ show_usage r.usage ^ ")"
  | Turn.Raw j -> "raw(" ^ show_json j ^ ")"
  | _ -> "?"

let show_events evs =
  "[" ^ String.concat "; " (List.map show_event evs) ^ "]"

let show_res_events = function
  | Ok evs -> "OK " ^ show_events evs
  | Error e -> show_error e

let j text =
  match Stream.Json.parse_opt text with Some v -> v | None -> Message.Null

let f bits = Message.Float (Int64.float_of_bits bits)
let fb bits = Int64.float_of_bits bits

let catb s b = s ^ String.make 1 (Char.chr b)

let tool name description schema =
  Provider_openai.make_tool ~name ~description ~input_schema:schema ()

let call id name input : Provider_openai.tool_call =
  { id; name; input; native = None }

let req messages =
  M.default_request ~provider:"mistral" ~model:"mistral-large" messages

let user_text t = M.User [ M.Text t ]
let asst_text t = M.Assistant [ M.AText t ]

let res_json_line r = line (show_res_json r)
let res_list_line r = line (show_res_list r)
let res_events_line r = line (show_res_events r)
let body_line r = res_json_line (M.body r)

let lower_msgs_line msgs = res_list_line (M.lower_messages (req msgs))

let thinking_line label jj =
  line (label ^ bool_s (M.is_thinking_content (Some jj)))

let thinking_none_line label =
  line (label ^ bool_s (M.is_thinking_content None))

let usage_line label jj = line (label ^ show_usage (M.map_usage (Some jj)))
let usage_none_line label = line (label ^ show_usage (M.map_usage None))

let units_line label jj =
  line (label ^ show_json (Message.Array (M.thinking_units (Some jj))))

let units_none_line label =
  line (label ^ show_json (Message.Array (M.thinking_units None)))

let show_media (m : M.media) =
  "media(" ^ esc m.media_type ^ ","
  ^ (match m.source with
    | M.Base64 d -> "base64:" ^ esc d
    | M.Url u -> "url:" ^ esc u)
  ^ ")"

let media_file_line mime uri =
  line (show_media (M.media_of_tool_file ~mime ~uri))

let asset_line asset = line (show_media (M.media_of_asset asset))

let finish_tool_line t = line (show_events (M.finish_tool_events t))
let sse_line include_raw body =
  res_events_line (M.parse_sse ~include_raw body)

let tool_call_line normalize c = line (show_json (M.lower_tool_call normalize c))
let lower_tool_line t = line (show_json (M.lower_tool t))
let delta_line label jj = line (label ^ esc (M.tool_delta_text jj))
let late_line label jj = line (label ^ bool_s (M.has_late_content jj))

(* ---------- cases ---------- *)

let c_consts () =
  case "consts";
  line ("adapter=" ^ esc M.adapter);
  line ("api_name=" ^ esc M.api_name);
  line ("provider_id=" ^ esc M.provider_id);
  line ("metadata_key=" ^ esc M.metadata_key);
  line ("env_var=" ^ esc M.env_var);
  line ("default_base_url=" ^ esc M.default_base_url);
  line ("path=" ^ esc M.path);
  line
    ("native_keys=["
    ^ String.concat "," (List.map esc M.native_keys)
    ^ "]")

let valid_line id =
  line ("valid(" ^ esc id ^ ")=" ^ bool_s (M.valid_tool_id id))

let hash_line id = line ("hash(" ^ esc id ^ ")=" ^ esc (M.hash_tool_id id))

let c_tool_ids () =
  case "tool-ids";
  valid_line "Ab3dEf7h9";
  valid_line "123456789";
  valid_line "abcdefghi";
  valid_line "Ab3dEf7h";
  valid_line "Ab3dEf7h99";
  valid_line "Ab3dEf7h!";
  valid_line "";
  valid_line "abc def12";
  let uni = catb (catb "abcd" 195) 169 in
  valid_line (uni ^ "wxyz");
  hash_line "";
  hash_line "a";
  hash_line "call_123";
  hash_line "foo";
  hash_line "foo:1";
  hash_line "tool-call-id-42";
  hash_line "generated:0";
  hash_line "id:xyz";
  hash_line "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";
  hash_line (catb "caf" 195 ^ "");
  let uni2 = catb "caf" 195 in
  hash_line (catb uni2 169);
  let norm = M.tool_id_normalizer [ "ZZZZZZZZZ"; "some-id"; "short" ] in
  line ("norm(some-id)=" ^ esc (norm "some-id"));
  line ("norm(some-id)again=" ^ esc (norm "some-id"));
  line ("norm(ZZZZZZZZZ)=" ^ esc (norm "ZZZZZZZZZ"));
  line ("norm(short)=" ^ esc (norm "short"));
  line ("norm(other)=" ^ esc (norm "other"));
  let hfoo = M.hash_tool_id "foo" in
  let norm2 = M.tool_id_normalizer [ hfoo ] in
  line ("norm-collide(foo)=" ^ esc (norm2 "foo"));
  let norm3 = M.tool_id_normalizer [ hfoo; M.hash_tool_id "foo:1" ] in
  line ("norm-collide2(foo)=" ^ esc (norm3 "foo"));
  line ("norm-collide2(foo)again=" ^ esc (norm3 "foo"));
  let messages =
    [
      user_text "hi";
      M.Assistant
        [
          M.AText "t";
          M.ATool_call (call "id-one" "f" Message.Null);
          M.ATool_call (call "id-two" "g" Message.Null);
        ];
      M.Tool_results
        [ { M.id = "id-three"; name = "h"; result = `Json Message.Null } ];
      M.System "sys";
    ]
  in
  line
    ("history=["
    ^ String.concat "," (List.map esc (M.history_tool_ids messages))
    ^ "]")

let media_b64 mt data =
  res_json_line (M.lower_media { M.media_type = mt; source = M.Base64 data })

let media_url mt url =
  res_json_line (M.lower_media { M.media_type = mt; source = M.Url url })

let c_media () =
  case "media";
  media_b64 "audio/mpeg" "QUJD";
  media_url "audio/mpeg" "https://x/a.mp3";
  media_b64 "Audio/MP3" "AA==";
  media_b64 "image/png" "aGVsbG8=";
  media_b64 "IMAGE/PNG" "aGVsbG8=";
  media_url "image/jpeg" "https://x/i.jpg";
  media_url "application/pdf" "https://x/d.pdf";
  media_b64 "application/PDF" "UERG";
  media_b64 "video/mp4" "AAAA";
  media_url "text/plain" "https://x/t";
  media_b64 "image" "AAAA";
  media_b64 "" "AAAA";
  media_url "audio/" "";
  media_file_line "image/png" "data:image/png;base64,iVBOR";
  media_file_line "image/png" "data:raw";
  media_file_line "image/png" "data:";
  media_file_line "audio/wav" "http://x/a.wav";
  media_file_line "audio/wav" "https://x/a.wav";
  media_file_line "audio/wav" "QUJD";
  media_file_line "audio/wav" "DATA:x,y";
  media_file_line "audio/wav" "data:a,b,c";
  media_file_line "audio/wav" "";
  asset_line
    {
      Ai_core.Media.source =
        Ai_core.Media.Url
          { url = "https://x/i.png"; media_type = None; expires_at = None };
      media_type = "image/png";
    };
  asset_line
    {
      Ai_core.Media.source =
        Ai_core.Media.Ref
          { provider = "p"; id = "r1"; media_type = None };
      media_type = "image/png";
    };
  asset_line
    {
      Ai_core.Media.source =
        Ai_core.Media.Base64 { data = "QUJD"; media_type = "image/png" };
      media_type = "image/png";
    };
  let bytes_asset data =
    {
      Ai_core.Media.source =
        Ai_core.Media.Bytes { data; media_type = "text/plain" };
      media_type = "text/plain";
    }
  in
  asset_line (bytes_asset "hello");
  asset_line (bytes_asset "h");
  asset_line (bytes_asset "he");
  asset_line (bytes_asset "");
  let bin = catb (catb (catb "" 0) 255) 128 in
  asset_line
    {
      Ai_core.Media.source =
        Ai_core.Media.Bytes { data = bin; media_type = "application/octet-stream" };
      media_type = "application/octet-stream";
    };
  let cparts =
    [
      Ai_core.Content_part.Text "look ";
      Ai_core.Content_part.Media
        {
          asset =
            {
              Ai_core.Media.source =
                Ai_core.Media.Bytes
                  { data = "img"; media_type = "image/png" };
              media_type = "image/png";
            };
          filename = None;
          native = None;
        };
    ]
  in
  lower_msgs_line [ M.user_of_canonical cparts ];
  lower_msgs_line [ M.assistant_of_canonical cparts ];
  lower_msgs_line
    [ M.assistant_of_canonical [ Ai_core.Content_part.Text "only text" ] ]

let thinking_obj units_json =
  j ("{\"type\":\"thinking\",\"thinking\":" ^ units_json ^ "}")

let lower_user_line parts = res_json_line (M.lower_user parts)

let lower_assistant_line parts =
  let normalize = M.tool_id_normalizer [] in
  res_json_line (M.lower_assistant normalize parts)

let c_user_assistant () =
  case "user-assistant";
  lower_user_line [];
  lower_user_line [ M.Text "hello "; M.Text "world" ];
  lower_user_line
    [
      M.Text "see ";
      M.Media
        { M.media_type = "image/png"; source = M.Url "https://x/i.png" };
      M.Text "!";
    ];
  lower_user_line
    [ M.Media { M.media_type = "video/mp4"; source = M.Base64 "AA" } ];
  thinking_line "thinking(valid)="
    (thinking_obj "[{\"type\":\"text\",\"text\":\"a\"}]");
  thinking_line "thinking(empty-units)=" (thinking_obj "[]");
  thinking_line "thinking(unit-no-fields)=" (thinking_obj "[{}]");
  thinking_line "thinking(unit-type-int)=" (thinking_obj "[{\"type\":3}]");
  thinking_line "thinking(unit-text-int)=" (thinking_obj "[{\"text\":3}]");
  thinking_line "thinking(unit-string)=" (thinking_obj "[\"x\"]");
  thinking_line "thinking(not-array)="
    (j "{\"type\":\"thinking\",\"thinking\":\"x\"}");
  thinking_line "thinking(wrong-type)="
    (j "{\"type\":\"text\",\"thinking\":[]}");
  thinking_line "thinking(no-thinking-field)=" (j "{\"type\":\"thinking\"}");
  thinking_none_line "thinking(none)=";
  thinking_line "thinking(string)=" (Message.String "thinking");
  thinking_line "thinking(extra-fields)="
    (j
       "{\"type\":\"thinking\",\"thinking\":[{\"text\":\"a\",\"sig\":\"s\"}],\"id\":\"t1\"}");
  lower_assistant_line [];
  lower_assistant_line [ M.AText "Hello"; M.AText " world" ];
  lower_assistant_line
    [
      M.AReasoning { text = "secret"; native_thinking = None };
      M.AText "answer";
    ];
  lower_assistant_line
    [
      M.AText "before ";
      M.AReasoning
        {
          text = "think";
          native_thinking =
            Some (thinking_obj "[{\"type\":\"text\",\"text\":\"think\"}]");
        };
      M.AText "after";
    ];
  lower_assistant_line
    [
      M.AReasoning
        {
          text = "bad";
          native_thinking =
            Some (j "{\"type\":\"thinking\",\"thinking\":[{\"text\":3}]}");
        };
      M.AReasoning
        {
          text = "good";
          native_thinking = Some (thinking_obj "[{\"text\":\"good\"}]");
        };
      M.AText "x";
    ];
  lower_assistant_line
    [
      M.ATool_call (call "call-1" "get_weather" (j "{\"city\":\"Oslo\",\"days\":3}"));
      M.AText "calling";
      M.ATool_call (call "Ab3dEf7h9" "noop" (Message.Object []));
    ];
  lower_assistant_line
    [ M.AMedia { M.media_type = "image/png"; source = M.Base64 "AA" } ];
  lower_assistant_line
    [
      M.AReasoning
        {
          text = "only";
          native_thinking = Some (thinking_obj "[{\"text\":\"only\"}]");
        };
    ]

let c_tool_results () =
  case "tool-results";
  let normalize = M.tool_id_normalizer [] in
  res_list_line
    (M.lower_tool_results normalize
       [
         {
           M.id = "call-1";
           name = "f";
           result = `Json (j "{\"temp\":21.5,\"ok\":true}");
         };
       ]);
  res_list_line
    (M.lower_tool_results normalize
       [
         {
           M.id = "Ab3dEf7h9";
           name = "g";
           result = `Json (Message.String "plain");
         };
       ]);
  res_list_line
    (M.lower_tool_results normalize
       [
         {
           M.id = "c3";
           name = "h";
           result = `Content [ M.CText "part1 "; M.CText "part2" ];
         };
       ]);
  res_list_line
    (M.lower_tool_results normalize
       [
         {
           M.id = "c4";
           name = "h";
           result =
             `Content
               [
                 M.CText "see";
                 M.CFile
                   {
                     mime = "image/png";
                     uri = "data:image/png;base64,iVBOR";
                     name = Some "i.png";
                   };
               ];
         };
       ]);
  res_list_line
    (M.lower_tool_results normalize
       [
         {
           M.id = "c5";
           name = "h";
           result =
             `Content
               [
                 M.CFile
                   {
                     mime = "audio/wav";
                     uri = "https://x/a.wav";
                     name = None;
                   };
               ];
         };
       ]);
  res_list_line
    (M.lower_tool_results normalize
       [ { M.id = "c6"; name = "h"; result = `Content [] } ]);
  res_list_line
    (M.lower_tool_results normalize
       [
         {
           M.id = "c7";
           name = "h";
           result =
             `Content
               [
                 M.CFile
                   {
                     mime = "application/pdf";
                     uri = "JVBERi0=";
                     name = None;
                   };
               ];
         };
         { M.id = "c8"; name = "h"; result = `Json (Message.Int 42) };
       ]);
  line (esc (M.wrap_system_update "plain"));
  line (esc (M.wrap_system_update "a<b> & \"q\" 'x'"));
  line (esc (M.wrap_system_update ""));
  line (esc (M.wrap_system_update "&&<<>>"))

let c_messages () =
  case "messages";
  res_list_line (M.lower_messages (req [ user_text "hi" ]));
  res_list_line
    (M.lower_messages { (req [ user_text "hi" ]) with system = [ "be terse" ] });
  res_list_line
    (M.lower_messages
       { (req [ user_text "hi" ]) with system = [ "one"; "two"; "" ] });
  lower_msgs_line
    [ user_text "a"; M.System "note <b>now</b>"; user_text "b" ];
  lower_msgs_line [ user_text "q"; asst_text "partial ans" ];
  lower_msgs_line
    [
      user_text "q";
      M.Assistant [ M.ATool_call (call "c1" "f" Message.Null) ];
    ];
  lower_msgs_line [ asst_text ""; user_text "q" ];
  lower_msgs_line [ asst_text "  \t\n "; user_text "q" ];
  let ff = catb "" 12 in
  lower_msgs_line [ asst_text ff; user_text "q" ];
  lower_msgs_line
    [
      M.Assistant [ M.AReasoning { text = "hidden"; native_thinking = None } ];
      user_text "q";
    ];
  lower_msgs_line
    [
      M.Assistant
        [
          M.AReasoning
            {
              text = "hidden";
              native_thinking = Some (thinking_obj "[{\"text\":\"hidden\"}]");
            };
        ];
      user_text "q";
    ];
  lower_msgs_line
    [ M.Assistant [ M.AMedia { M.media_type = "image/png"; source = M.Base64 "AA" } ] ];
  lower_msgs_line
    [
      M.Assistant
        [ M.AText " "; M.ATool_call (call "c9" "f" Message.Null) ];
    ];
  lower_msgs_line
    [
      user_text "weather?";
      M.Assistant
        [ M.ATool_call (call "call-abc" "get_weather" (j "{\"city\":\"Oslo\"}")) ];
      M.Tool_results
        [
          {
            M.id = "call-abc";
            name = "get_weather";
            result = `Json (j "{\"temp\":3}");
          };
        ];
    ];
  lower_msgs_line [];
  res_list_line (M.lower_messages { (req []) with system = [ "sys only" ] });
  lower_msgs_line [ asst_text "ans"; M.System "later" ]

let c_body () =
  case "body";
  body_line (req [ user_text "hi" ]);
  body_line
    {
      (req [ user_text "hi" ]) with
      tools =
        [
          tool "get_weather" "weather lookup"
            (j
               "{\"type\":\"object\",\"properties\":{\"city\":{\"type\":\"string\"}},\"required\":[\"city\"]}");
          tool "noop" "" (Message.Object []);
        ];
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      tools = [ tool "f" "d" Message.Null ];
      tool_choice = Some Provider_openai.Auto;
    };
  body_line
    { (req [ user_text "hi" ]) with tool_choice = Some Provider_openai.None_choice };
  body_line
    { (req [ user_text "hi" ]) with tool_choice = Some Provider_openai.Required };
  body_line
    {
      (req [ user_text "hi" ]) with
      tool_choice = Some (Provider_openai.Function "get_weather");
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      max_tokens = Some 1024;
      seed = Some 42;
      temperature = Some (fb 0x3ff8000000000000L);
      top_p = Some (fb 0x3fe0000000000000L);
      frequency_penalty = Some (fb 0xbfe0000000000000L);
      presence_penalty = Some (fb 0x0L);
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      temperature = Some (fb 0x8000000000000000L);
      max_tokens = Some (-5);
      seed = Some 0;
    };
  body_line { (req [ user_text "hi" ]) with stop = Some [ "END"; "\n\n" ] };
  body_line { (req [ user_text "hi" ]) with stop = Some [] };
  body_line { (req [ user_text "hi" ]) with affinity = Some "aff-1" };
  body_line
    {
      (req [ user_text "hi" ]) with
      affinity = Some "aff-1";
      options =
        { M.default_options with prompt_cache_key = Some "opt-key" };
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      affinity = Some "aff-1";
      cache_none = true;
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      cache_affinity = Some false;
      options =
        { M.default_options with prompt_cache_key = Some "opt-key" };
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      affinity = Some "aff-1";
      cache_affinity = Some true;
    };
  body_line
    { (req [ user_text "hi" ]) with disable_parallel_tool_use = true };
  body_line
    {
      (req [ user_text "hi" ]) with
      disable_parallel_tool_use = true;
      options =
        { M.default_options with parallel_tool_calls = Some true };
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      options =
        { M.default_options with parallel_tool_calls = Some false };
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      options =
        {
          M.default_options with
          safe_prompt = Some true;
          document_image_limit = Some (fb 0x401c000000000000L);
          document_page_limit = Some (fb 0x3ff8000000000000L);
          reasoning_effort = Some "high";
        };
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      options = { M.default_options with prompt_mode_reasoning = true };
    };
  body_line
    {
      (req [ user_text "hi" ]) with
      options =
        {
          M.default_options with
          prompt_mode_reasoning = true;
          reasoning_effort = Some "low";
        };
    };
  lower_tool_line (tool "f" "desc" (j "{\"type\":\"object\"}"));
  body_line
    (req
       [
         M.Assistant
           [ M.AMedia { M.media_type = "image/png"; source = M.Base64 "AA" } ];
       ]);
  body_line
    (M.default_request ~provider:"other-provider" ~model:"codestral-latest"
       [ user_text "x" ])

let jts_line jj = line (esc (Provider_openai.json_to_string jj))

let c_json_floats () =
  case "json-to-string";
  jts_line Message.Null;
  jts_line (Message.Bool true);
  jts_line (Message.Bool false);
  jts_line (Message.Int 0);
  jts_line (Message.Int (-4611686018427387904));
  jts_line (Message.Int 4611686018427387903);
  jts_line (f 0x0L);
  jts_line (f 0x8000000000000000L);
  jts_line (f 0x4000000000000000L);
  jts_line (f 0x4004000000000000L);
  jts_line (f 0xc004000000000000L);
  jts_line (f 0x3fb999999999999aL);
  jts_line (f 0x3fd5555555555555L);
  jts_line (f 0x444b1ae4d6e2ef50L);
  jts_line (f 0x40f86a0800000000L);
  jts_line (f 0x412e847f00000000L);
  jts_line (f 0x3f1a36e2eb1c432dL);
  jts_line (f 0x3ee4f8b588e368f1L);
  jts_line (f 0x4132d687cccccccdL);
  jts_line (f 0x430c6bf526340000L);
  jts_line (f 0x419d6f3454000000L);
  jts_line (f 0x400921fb54442d18L);
  jts_line (f 0x7e37e43c8800759cL);
  jts_line (f 0x7ff0000000000000L);
  jts_line (f 0xfff0000000000000L);
  jts_line (f 0x7ff8000000000000L);
  jts_line (f 0xfff8000000000000L);
  jts_line (f 0x1L);
  jts_line (f 0x10000000000000L);
  jts_line (f 0x7fefffffffffffffL);
  jts_line (f 0x4330000000000000L);
  jts_line (f 0x4340000000000000L);
  jts_line (f 0x3fd3333333333333L);
  jts_line (f 0x44dfde9f10a8d361L);
  jts_line (f 0x3e7ad7f29abcaf48L);
  jts_line (f 0x405edd2f1a9fbe77L);
  jts_line (f 0x54b249ad2594c37dL);
  jts_line (f 0x3deb7cdfd9d7bdbbL);
  jts_line (f 0x416312cfe0000000L);
  jts_line (f 0x4341c37937e08000L);
  jts_line (f 0x4376345785d8a000L);
  jts_line (f 0x3fe6666666666666L);
  jts_line (f 0x4059100000000000L);
  jts_line (f 0x4025000000000000L);
  jts_line (Message.String "");
  jts_line (Message.String "plain");
  let esc_s = "q\"bs\\nl" in
  let esc2 = catb esc_s 10 in
  let esc3 = catb (catb (catb (catb (catb esc2 13) 9) 8) 12) 1 in
  let esc4 = catb (catb (catb esc3 31) 127) 195 in
  jts_line (Message.String (catb esc4 169));
  jts_line (j "[1,\"a\",[true,null],{\"k\":1.5}]");
  jts_line (j "{\"a\":1,\"a\":2}");
  jts_line (j "{}");
  jts_line (j "[]");
  jts_line (j "{\"deep\":{\"x\":[{\"y\":-0.25}]}}");
  let normalize = M.tool_id_normalizer [] in
  tool_call_line normalize (call "c1" "f" (j "{\"t\":0.1,\"n\":1e21}"));
  res_list_line
    (M.lower_tool_results normalize
       [ { M.id = "c1"; name = "f"; result = `Json (f 0x3fd5555555555555L) } ])

let c_finish_usage () =
  case "finish-usage";
  let fin label raw =
    line
      ("finish(" ^ label ^ ")="
      ^ Turn.finish_reason_to_string (M.map_finish_reason raw))
  in
  fin "stop" "stop";
  fin "length" "length";
  fin "model_length" "model_length";
  fin "tool_calls" "tool_calls";
  fin "content_filter" "content_filter";
  fin "error" "error";
  fin "network_error" "network_error";
  fin "banana" "banana";
  fin "empty" "";
  fin "STOP" "STOP";
  usage_none_line "usage(none)=";
  usage_line "usage(null)=" Message.Null;
  usage_line "usage(int)=" (Message.Int 3);
  usage_line "usage(empty)=" (j "{}");
  usage_line "usage(basic)="
    (j "{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120}");
  usage_line "usage(no-total)="
    (j "{\"prompt_tokens\":100,\"completion_tokens\":20}");
  usage_line "usage(only-input)=" (j "{\"prompt_tokens\":100}");
  usage_line "usage(only-output)=" (j "{\"completion_tokens\":7}");
  usage_line "usage(cached-top)="
    (j "{\"prompt_tokens\":100,\"num_cached_tokens\":30,\"completion_tokens\":5}");
  usage_line "usage(cached-details)="
    (j
       "{\"prompt_tokens\":100,\"prompt_tokens_details\":{\"cached_tokens\":25},\"completion_tokens\":5}");
  usage_line "usage(cached-singular)="
    (j
       "{\"prompt_tokens\":100,\"prompt_token_details\":{\"cached_tokens\":15},\"completion_tokens\":5}");
  usage_line "usage(cached-details-nocached)="
    (j
       "{\"prompt_tokens\":100,\"prompt_tokens_details\":{\"other\":1},\"prompt_token_details\":{\"cached_tokens\":9},\"completion_tokens\":5}");
  usage_line "usage(cached-over)="
    (j "{\"prompt_tokens\":50,\"num_cached_tokens\":80,\"completion_tokens\":5}");
  usage_line "usage(cached-negative)="
    (j "{\"prompt_tokens\":50,\"num_cached_tokens\":-5,\"completion_tokens\":5}");
  usage_line "usage(cached-noinput)="
    (j "{\"num_cached_tokens\":30,\"completion_tokens\":5}");
  usage_line "usage(fractional)="
    (j "{\"prompt_tokens\":10.5,\"completion_tokens\":2.25,\"num_cached_tokens\":0.75}");
  usage_line "usage(total-float)="
    (j "{\"prompt_tokens\":10,\"total_tokens\":99.5}");
  usage_line "usage(cached-string)="
    (j "{\"prompt_tokens\":10,\"num_cached_tokens\":\"30\"}");
  usage_line "usage(huge)="
    (j "{\"prompt_tokens\":1e999,\"completion_tokens\":1}");
  usage_line "usage(neg-input)="
    (j "{\"prompt_tokens\":-10,\"num_cached_tokens\":5,\"completion_tokens\":3}");
  usage_line "usage(details-not-obj)="
    (j "{\"prompt_tokens\":10,\"prompt_tokens_details\":5}")

let run_stream include_raw payloads =
  let parser = M.create_parser ~include_raw () in
  List.iter
    (fun p ->
      let r = M.step parser p in
      line ("STEP " ^ esc p ^ " => " ^ show_res_events r))
    payloads;
  line ("FINISH => " ^ show_res_events (M.finish_events parser))

let c_stream_text () =
  case "stream-text";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"Hel\"}}]}";
      "{\"choices\":[{\"delta\":{\"content\":\"lo\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":2,\"total_tokens\":12}}";
    ];
  case "stream-text-array";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"text\",\"text\":\"A\"},{\"type\":\"text\",\"text\":\"B\"}]}}]}";
      "{\"choices\":[{\"delta\":{\"content\":\"\"}}]}";
      "{\"choices\":[{\"delta\":{\"content\":null}}]}";
      "{\"choices\":[{\"delta\":{\"content\":42}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-thinking";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"thinking\",\"thinking\":\"deep \"}]}}]}";
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"thinking\",\"thinking\":[{\"type\":\"text\",\"text\":\"thought\"}]}]}}]}";
      "{\"choices\":[{\"delta\":{\"content\":\"answer\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-thinking-fields";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"thinking\",\"id\":\"t1\",\"thinking\":[{\"text\":\"one\"}],\"sig\":\"a\"}]}}]}";
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"thinking\",\"sig\":\"b\",\"extra\":7,\"thinking\":[{\"text\":\"two\"},{\"type\":3,\"text\":\"bad\"},\"str\",{\"type\":\"text\"}]}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-thinking-empty";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"thinking\",\"thinking\":[]}]}}]}";
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"thinking\"}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-switching";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"t1\"}}]}";
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"thinking\",\"thinking\":\"r1\"}]}}]}";
      "{\"choices\":[{\"delta\":{\"content\":\"t2\"}}]}";
      "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"other\",\"x\":1}]}}]}";
      "{\"choices\":[{\"delta\":{\"content\":\"t3\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-no-choices";
  run_stream false
    [
      "{}";
      "{\"choices\":[]}";
      "{\"choices\":[{}]}";
      "{\"choices\":[{\"delta\":{}}]}";
      "{\"choices\":[{\"delta\":{\"content\":\"x\"},\"finish_reason\":5}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-multi-choice";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"first\"}},{\"delta\":{\"content\":\"second\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"},{\"delta\":{},\"finish_reason\":\"length\"}]}";
    ];
  case "stream-unicode";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"caf\\u00e9 \\ud83d\\ude00 \\ud800 end\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-raw";
  run_stream true
    [
      "{\"choices\":[{\"delta\":{\"content\":\"x\"}}]}";
      "[DONE]";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ]

let c_stream_tools () =
  case "stream-tool-basic";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"calling\"}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"call-1\",\"function\":{\"name\":\"get_weather\",\"arguments\":\"{\\\"city\\\":\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"\\\"Oslo\\\"}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-late-name";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"c1\",\"function\":{\"arguments\":\"{\\\"a\\\":\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"name\":\"f\",\"arguments\":\"1}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-pending-finish";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-tool-pending-length";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"length\"}]}";
    ];
  case "stream-tool-two-index";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"id\":\"second\",\"function\":{\"name\":\"g\",\"arguments\":\"{}\"}},{\"index\":0,\"id\":\"first\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-id-keys";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"id\":\"toolB\",\"function\":{\"name\":\"g\",\"arguments\":\"{}\"}},{\"id\":\"toolA\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-mixed-keys";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":2,\"id\":\"i2\",\"function\":{\"name\":\"c\",\"arguments\":\"{}\"}},{\"id\":\"keyA\",\"function\":{\"name\":\"a\",\"arguments\":\"{}\"}},{\"index\":0,\"id\":\"i0\",\"function\":{\"name\":\"b\",\"arguments\":\"{}\"}},{\"index\":1,\"id\":\"i1\",\"function\":{\"name\":\"d\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-mixed-keys2";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"id\":\"k1\",\"function\":{\"name\":\"a\",\"arguments\":\"{}\"}},{\"index\":5,\"id\":\"i5\",\"function\":{\"name\":\"b\",\"arguments\":\"{}\"}},{\"index\":4,\"id\":\"i4\",\"function\":{\"name\":\"c\",\"arguments\":\"{}\"}},{\"index\":3,\"id\":\"i3\",\"function\":{\"name\":\"d\",\"arguments\":\"{}\"}},{\"index\":2,\"id\":\"i2\",\"function\":{\"name\":\"e\",\"arguments\":\"{}\"}},{\"index\":1,\"id\":\"i1\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-anonymous";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"name\":\"f\",\"arguments\":\"{\\\"x\\\":\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"arguments\":\"1}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-positions";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}},{\"function\":{\"name\":\"g\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-weird-ids";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"null\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"id\":\"  spaced  \",\"function\":{\"name\":\"  g  \",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":2,\"id\":\"\",\"function\":{\"name\":\"\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"length\"}]}";
    ];
  case "stream-tool-float-index";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1.9,\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1e30,\"id\":\"b\",\"function\":{\"name\":\"g\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":\"0\",\"id\":\"c\",\"function\":{\"name\":\"h\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-args-object";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":{\"x\":1,\"y\":[2,3]}}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"id\":\"b\",\"function\":{\"name\":\"g\",\"arguments\":42}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-bad-input";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"not json\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"id\":\"b\",\"function\":{\"name\":\"g\",\"arguments\":\"\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":2,\"id\":\"c\",\"function\":{\"name\":\"h\",\"arguments\":\"  null \"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-stop-upgrade";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-tool-empty-array";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"keep\",\"tool_calls\":[]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":{}}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-tool-reuse-id";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"same-id\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1,\"id\":\"same-id\",\"function\":{\"name\":\"g\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-tool-name-overwrite";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"a\",\"function\":{\"name\":\"first\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"name\":\"second\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ]

let c_stream_finish () =
  case "stream-finish-length";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"cut\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"model_length\"}]}";
    ];
  case "stream-finish-filter";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"content_filter\"}]}";
    ];
  case "stream-finish-error";
  run_stream false [ "{\"choices\":[{\"delta\":{},\"finish_reason\":\"error\"}]}" ];
  case "stream-finish-network";
  run_stream false
    [ "{\"choices\":[{\"delta\":{},\"finish_reason\":\"network_error\"}]}" ];
  case "stream-finish-unknown";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"x\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"banana\"}]}";
    ];
  case "stream-late-content";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"x\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
      "{\"choices\":[{\"delta\":{\"content\":\"late\"}}]}";
    ];
  case "stream-late-usage";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"x\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
      "{\"usage\":{\"prompt_tokens\":5,\"completion_tokens\":1}}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"arguments\":null}}]}}]}";
    ];
  case "stream-late-tool";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"arguments\":0}}]}}]}";
    ];
  case "stream-usage-mid";
  run_stream false
    [
      "{\"usage\":{\"prompt_tokens\":3,\"completion_tokens\":1}}";
      "{\"choices\":[{\"delta\":{\"content\":\"x\"}}],\"usage\":null}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":9,\"completion_tokens\":4,\"num_cached_tokens\":2}}";
    ];
  case "stream-double-finish";
  let parser = M.create_parser ~include_raw:false () in
  res_events_line
    (M.step parser "{\"choices\":[{\"delta\":{\"content\":\"x\"}}]}");
  res_events_line
    (M.step parser "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}");
  line ("FIN1 " ^ show_res_events (M.finish_events parser));
  line ("FIN2 " ^ show_res_events (M.finish_events parser));
  line
    ("STEP-AFTER "
    ^ show_res_events
        (M.step parser "{\"choices\":[{\"delta\":{\"content\":\"late\"}}]}"));
  case "stream-no-finish";
  run_stream false [ "{\"choices\":[{\"delta\":{\"content\":\"x\"}}]}" ];
  case "stream-done-only";
  run_stream false [ "[DONE]" ];
  case "stream-invalid-json";
  run_stream false [ "not json" ];
  case "stream-invalid-json2";
  run_stream false [ "{\"choices\":[}" ];
  case "stream-empty-payload";
  run_stream false [ "" ];
  case "stream-done-space";
  run_stream false [ " [DONE]" ];
  case "stream-bad-escape";
  run_stream false
    [ "{\"choices\":[{\"delta\":{\"content\":\"bad\\xescape\"}}]}" ];
  case "stream-trailing";
  run_stream false [ "{\"choices\":[]} extra" ];
  case "stream-numbers";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":1e2,\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}],\"usage\":{\"prompt_tokens\":0123,\"completion_tokens\":1.50}}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}";
    ];
  case "stream-bigint";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"x\"}}],\"usage\":{\"prompt_tokens\":4611686018427387904,\"completion_tokens\":4611686018427387903}}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-dup-keys";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"first\",\"content\":\"second\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ]

let c_stream_errors () =
  case "stream-error-429";
  run_stream false
    [ "{\"error\":{\"message\":\"Rate limit exceeded\",\"code\":429}}" ];
  case "stream-error-401";
  run_stream false
    [ "{\"error\":{\"message\":\"Invalid API key\",\"code\":401}}" ];
  case "stream-error-500";
  run_stream false
    [ "{\"error\":{\"message\":\"Internal server error\",\"code\":500}}" ];
  case "stream-error-float-code";
  run_stream false
    [ "{\"error\":{\"message\":\"slow down\",\"code\":429.7}}" ];
  case "stream-error-string-code";
  run_stream false
    [ "{\"error\":{\"message\":\"bad request\",\"code\":\"invalid_request\"}}" ];
  case "stream-error-no-message";
  run_stream false [ "{\"error\":{\"code\":400}}" ];
  case "stream-error-context";
  run_stream false
    [
      "{\"error\":{\"message\":\"This model's maximum context length is 128000 tokens\",\"code\":400}}";
    ];
  case "stream-error-quota";
  run_stream false
    [ "{\"error\":{\"message\":\"You exceeded your current quota\",\"code\":429}}" ];
  case "stream-error-string";
  run_stream false [ "{\"error\":\"oops\"}" ];
  case "stream-error-int";
  run_stream false [ "{\"error\":123}" ];
  case "stream-error-null";
  run_stream false
    [
      "{\"error\":null,\"choices\":[{\"delta\":{\"content\":\"ok\"}}]}";
      "{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
    ];
  case "stream-error-after-text";
  run_stream false
    [
      "{\"choices\":[{\"delta\":{\"content\":\"partial\"}}]}";
      "{\"error\":{\"message\":\"stream died\",\"code\":503}}";
    ]

let c_sse () =
  case "sse-basic";
  sse_line false
    "data: {\"choices\":[{\"delta\":{\"content\":\"hi\"}}]}\n\ndata: {\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}\n\ndata: [DONE]\n";
  case "sse-crlf";
  sse_line false
    "data: {\"choices\":[{\"delta\":{\"content\":\"hi\"}}]}\r\n\r\ndata:{\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}\r\n";
  case "sse-noise";
  sse_line false
    ": keepalive\nevent: message\ndata:   {\"choices\":[{\"delta\":{\"content\":\"x\"}}]}  \nfoo: bar\ndata: {\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}";
  case "sse-empty";
  sse_line false "";
  case "sse-no-data";
  sse_line false "event: ping\n\n";
  case "sse-error-mid";
  sse_line false
    "data: {\"choices\":[{\"delta\":{\"content\":\"x\"}}]}\ndata: {\"error\":{\"message\":\"boom\",\"code\":500}}\ndata: {\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}\n";
  case "sse-raw";
  sse_line true
    "data: {\"choices\":[{\"delta\":{\"content\":\"x\"}}]}\ndata: [DONE]\ndata: {\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}\n";
  case "sse-data-empty";
  sse_line false
    "data:\ndata: {\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}\n";
  case "sse-tools";
  sse_line false
    "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"a\",\"function\":{\"name\":\"f\",\"arguments\":\"{}\"}}]}}]}\ndata: {\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}\n"

let c_misc () =
  case "misc";
  line ("trim=" ^ esc (M.trim "  hi\t\n"));
  let ff = catb (catb "" 12) 120 in
  line ("trim-ff=" ^ esc (M.trim (catb ff 12)));
  line ("trim-std-ff=" ^ esc (String.trim (catb ff 12)));
  line ("trim-empty=" ^ esc (M.trim "   "));
  delta_line "delta-text-obj=" (j "{\"function\":{\"arguments\":{\"a\":1}}}");
  delta_line "delta-text-str=" (j "{\"function\":{\"arguments\":\"raw\"}}");
  delta_line "delta-text-none=" (j "{}");
  delta_line "delta-text-arr=" (j "{\"function\":{\"arguments\":[1]}}");
  late_line "late(none)=" (j "{}");
  late_line "late(empty-content)="
    (j "{\"choices\":[{\"delta\":{\"content\":\"\"}}]}");
  late_line "late(content-arr-empty)="
    (j "{\"choices\":[{\"delta\":{\"content\":[]}}]}");
  late_line "late(content-arr)="
    (j "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"text\"}]}}]}");
  late_line "late(tool-id)="
    (j "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"id\":\"x\"}]}}]}");
  late_line "late(tool-empty-id)="
    (j "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"id\":\"\"}]}}]}");
  late_line "late(tool-name)="
    (j "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"name\":\"f\"}}]}}]}");
  late_line "late(tool-args-null)="
    (j "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"arguments\":null}}]}}]}");
  late_line "late(tool-args-false)="
    (j "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"function\":{\"arguments\":false}}]}}]}");
  late_line "late(no-delta)=" (j "{\"choices\":[{}]}");
  units_line "units(str)=" (Message.String "solo");
  let u2 = M.thinking_units (Some (j "[{\"text\":\"a\"},{\"type\":2},\"x\",{\"type\":\"text\",\"text\":\"b\"}]")) in
  line ("units(arr)=" ^ show_json (Message.Array u2));
  line ("units-text=" ^ esc (M.thinking_text u2));
  units_none_line "units(none)=";
  units_line "units(int)=" (Message.Int 3);
  finish_tool_line
    { M.id = "x1"; name = Some "f"; input = "{\"a\":1}"; started = true };
  finish_tool_line { M.id = "x2"; name = None; input = ""; started = false };
  finish_tool_line
    { M.id = "x3"; name = Some "g"; input = "  "; started = true };
  let ff_in = catb "" 12 in
  finish_tool_line
    { M.id = "x4"; name = Some "g"; input = ff_in; started = true };
  finish_tool_line
    { M.id = "x5"; name = Some "g"; input = "[1,2"; started = true };
  finish_tool_line
    { M.id = "x6"; name = Some "g"; input = "\"str\""; started = true };
  finish_tool_line
    { M.id = "x7"; name = Some "g"; input = "123"; started = true };
  line ("starts=" ^ bool_s (M.starts_with "ab" "abc"));
  line ("starts2=" ^ bool_s (M.starts_with "abc" "ab"));
  line ("starts3=" ^ bool_s (M.starts_with "" "ab"))

let () =
  c_consts ();
  c_tool_ids ();
  c_media ();
  c_user_assistant ();
  c_tool_results ();
  c_messages ();
  c_body ();
  c_json_floats ();
  c_finish_usage ();
  c_stream_text ();
  c_stream_tools ();
  c_stream_finish ();
  c_stream_errors ();
  c_sse ();
  c_misc ()
