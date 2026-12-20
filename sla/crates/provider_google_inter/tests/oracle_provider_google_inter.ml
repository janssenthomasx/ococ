(* Differential oracle for provider_google_inter: runs the real
   lib/provider_google_inter.ml + lib/provider_responses.ml
   (oracle_src copies) and prints one canonical line per case;
   the SLA harness mirrors it case-for-case. JSON via
   Provider_openai.json_to_string, floats as IEEE bits in
   lowercase hex, strings escaped (\\ \n \r \t). *)
module G = Provider_google_inter
module R = Provider_responses

let line s = print_endline s
let case name = line ("case " ^ name)

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let hexbits f = Printf.sprintf "%Lx" (Int64.bits_of_float f)
let opt_str = function Some s -> esc s | None -> "none"
let opt_int = function Some n -> string_of_int n | None -> "none"
let opt_f64 = function Some f -> hexbits f | None -> "none"
let bool_s b = if b then "true" else "false"
let opt_bool = function Some b -> bool_s b | None -> "none"
let jtext j = Provider_openai.json_to_string j

let parse text =
  match Stream.Json.parse_opt text with Some j -> j | None -> Message.Null

let native_s = function
  | None -> "none"
  | Some entries ->
      String.concat ","
        (List.map (fun (k, v) -> k ^ "=" ^ jtext v) entries)

let metadata_s = function
  | None -> "none"
  | Some entries -> jtext (Message.Object entries)

let finish_s (f : Turn.finish_details) =
  Turn.finish_reason_to_string f.reason ^ "|" ^ opt_str f.detail ^ "|"
  ^ opt_str f.raw

let usage_s = function
  | None -> "none"
  | Some (u : Turn.usage) ->
      String.concat ","
        [
          opt_f64 u.contextTokens;
          opt_f64 u.inputTokens;
          opt_f64 u.outputTokens;
          opt_f64 u.nonCachedInputTokens;
          opt_f64 u.cacheReadInputTokens;
          opt_f64 u.cacheWriteInputTokens;
          opt_f64 u.reasoningTokens;
          opt_f64 u.totalTokens;
          opt_f64 u.cost_usd;
          opt_str u.cost_source;
        ]

let event_s (e : Turn.event) =
  match e with
  | Turn.Step_start { index } -> "ev|step_start|" ^ string_of_int index
  | Turn.Text_start { id; native } ->
      "ev|text_start|" ^ esc id ^ "|" ^ native_s native
  | Turn.Text_delta { id; text; native } ->
      "ev|text_delta|" ^ esc id ^ "|" ^ esc text ^ "|" ^ native_s native
  | Turn.Text_end { id; text; native } ->
      "ev|text_end|" ^ esc id ^ "|" ^ opt_str text ^ "|" ^ native_s native
  | Turn.Reasoning_start { id; native } ->
      "ev|reasoning_start|" ^ esc id ^ "|" ^ native_s native
  | Turn.Reasoning_delta { id; text; native } ->
      "ev|reasoning_delta|" ^ esc id ^ "|" ^ esc text ^ "|" ^ native_s native
  | Turn.Reasoning_end { id; text; native } ->
      "ev|reasoning_end|" ^ esc id ^ "|" ^ opt_str text ^ "|" ^ native_s native
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native } ->
      "ev|tool_input_start|" ^ esc id ^ "|" ^ esc name ^ "|" ^ opt_str namespace
      ^ "|" ^ opt_bool providerExecuted ^ "|" ^ native_s native
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      "ev|tool_input_delta|" ^ esc id ^ "|" ^ esc name ^ "|" ^ opt_str namespace
      ^ "|" ^ esc text
  | Turn.Tool_input_end { id; name; namespace; native } ->
      "ev|tool_input_end|" ^ esc id ^ "|" ^ esc name ^ "|" ^ opt_str namespace
      ^ "|" ^ native_s native
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      "ev|tool_input_error|" ^ esc id ^ "|" ^ esc name ^ "|" ^ opt_str namespace
      ^ "|" ^ esc raw
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      "ev|tool_call|" ^ esc id ^ "|" ^ esc name ^ "|" ^ opt_str namespace ^ "|"
      ^ jtext input ^ "|" ^ opt_bool providerExecuted ^ "|" ^ native_s native
  | Turn.Tool_result { id; name; namespace; result; providerExecuted; native; metadata } ->
      "ev|tool_result|" ^ esc id ^ "|" ^ esc name ^ "|" ^ opt_str namespace ^ "|"
      ^ jtext result ^ "|" ^ opt_bool providerExecuted ^ "|" ^ native_s native
      ^ "|" ^ metadata_s metadata
  | Turn.Tool_progress { id; metadata } ->
      "ev|tool_progress|" ^ esc id ^ "|" ^ metadata_s (Some metadata)
  | Turn.Step_finish { index; finish; usage; native } ->
      "ev|step_finish|" ^ string_of_int index ^ "|" ^ finish_s finish ^ "|"
      ^ usage_s usage ^ "|" ^ native_s native
  | Turn.Finish { finish; usage; native } ->
      "ev|finish|" ^ finish_s finish ^ "|" ^ usage_s usage ^ "|" ^ native_s native
  | Turn.Compaction { provider; id; representation } ->
      "ev|compaction|" ^ esc provider ^ "|" ^ opt_str id ^ "|"
      ^ (match representation with
         | Turn.Encrypted t -> "encrypted:" ^ esc t
         | Turn.Summary t -> "summary:" ^ opt_str t)
  | Turn.Raw j -> "ev|raw|" ^ jtext j

let events_print events = List.iter (fun e -> line (event_s e)) events

let http_s = function
  | None -> "none"
  | Some (h : Provider_error.http_context) ->
      esc h.url ^ "|" ^ string_of_int h.status ^ "|"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) h.headers)

let gerr (e : G.error) =
  line
    ("gerr|" ^ esc e.tag ^ "|" ^ esc e.problem ^ "|" ^ opt_int e.status ^ "|"
   ^ opt_str e.code ^ "|" ^ opt_int e.retry_after_ms ^ "|" ^ opt_str e.route
   ^ "|" ^ opt_str e.body ^ "|" ^ opt_str e.cause ^ "|" ^ http_s e.http ^ "|"
   ^ esc e.message);
  line ("retryable|" ^ bool_s (G.is_retryable e))

let rerr (e : Provider_openai.error) =
  line
    ("rerr|" ^ esc e.problem ^ "|" ^ opt_int e.status ^ "|" ^ opt_str e.code
   ^ "|" ^ opt_int e.retry_after_ms ^ "|" ^ opt_str e.body ^ "|"
   ^ opt_str e.cause ^ "|" ^ http_s e.http ^ "|" ^ esc e.message)

let body j = line ("body|" ^ jtext j)

let gresult = function Ok j -> body j | Error e -> gerr e

let rresult f =
  match f () with
  | j -> body j
  | exception Failure m -> line ("raised|" ^ esc m)

let sse payloads =
  String.concat "" (List.map (fun p -> "data: " ^ p ^ "\n\n") payloads)

let google_sse ?(include_raw = false) payloads =
  match G.google_parse_sse ~include_raw (sse payloads) with
  | Ok events -> events_print events
  | Error e -> gerr e

let google_body_raw b =
  match G.google_parse_sse b with
  | Ok events -> line ("ok|" ^ string_of_int (List.length events))
  | Error e -> gerr e

(* ---------- google request builders ---------- *)

let gtool name =
  G.tool ~name ~description:(name ^ " tool") (parse "{\"type\":\"object\"}")

let gtool_desc name desc = G.tool ~name ~description:desc (parse "{\"type\":\"object\"}")

let greq messages =
  G.default_google_request ~provider:"google" ~model:"gemini-3.8-flash" messages

let greq_updating messages =
  {
    (G.default_google_request ~provider:"google" ~model:"gemini-4-neon" messages)
    with
    G.system_updates = true;
  }

let call =
  G.Assistant
    [
      G.Tool_call_part
        {
          id = "call_1";
          name = "read";
          input = parse "{\"path\":\"a.txt\"}";
          signature = None;
        };
    ]

let result =
  G.Tool
    [
      G.Tool_result_part
        {
          id = "call_1";
          name = "read";
          result = G.Json_result (parse "{\"text\":\"contents\"}");
          provider_executed = false;
          native_item = None;
        };
    ]

let media kind media_type data uri : G.media =
  { kind; media_type; data; uri; filename = None }

let user_media m = G.User [ G.Media_content m ]

let gbody request = gresult (G.google_body request)

(* ---------- google body cases ---------- *)

let google_body_cases () =
  case "g-body-basic";
  gbody (greq [ G.user_text "Hi" ]);

  case "g-body-safety";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.options =
        {
          G.default_google_options with
          safety_settings =
            Some
              [
                ("HARM_CATEGORY_HARASSMENT", "BLOCK_LOW_AND_ABOVE");
                ("HARM_CATEGORY_HATE_SPEECH", "BLOCK_ONLY_HIGH");
              ];
        };
    };

  case "g-body-safety-nonprefix";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.options =
        {
          G.default_google_options with
          safety_settings =
            Some
              [
                ("SEXUALLY_EXPLICIT", "Block_None");
                ("HARM_CATEGORY_", "BLOCK_NONE");
              ];
        };
    };

  case "g-media-docx";
  gbody
    (greq
       [
         user_media
           (media "document"
              "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
              (Some "UEsDBA==") None);
       ]);

  case "g-media-docm-err";
  gbody
    (greq
       [
         user_media
           (media "document" "application/vnd.ms-word.document.macroenabled.12"
              (Some "UEsDBA==") None);
       ]);

  case "g-media-image-data";
  gbody (greq [ user_media (media "image" "image/png" (Some "AQID") None) ]);

  case "g-media-image-uri";
  gbody
    (greq
       [ user_media (media "image" "image/jpeg" None (Some "https://x.test/a.jpg")) ]);

  case "g-media-video-uri";
  gbody
    (greq
       [ user_media (media "video" "video/mp4" None (Some "https://x.test/v.mp4")) ]);

  case "g-media-video-data";
  gbody (greq [ user_media (media "video" "video/webm" (Some "AQID") None) ]);

  case "g-media-audio-data";
  gbody (greq [ user_media (media "audio" "audio/wav" (Some "AQID") None) ]);

  case "g-media-pdf";
  gbody (greq [ user_media (media "document" "application/pdf" (Some "AQID") None) ]);

  case "g-media-csv";
  gbody (greq [ user_media (media "document" "text/csv" (Some "YSxi") None) ]);

  case "g-media-textplain-err";
  gbody (greq [ user_media (media "document" "text/plain" (Some "aGk=") None) ]);

  case "g-media-noinline-err";
  gbody (greq [ user_media (media "image" "image/png" None None) ]);

  case "g-media-zip-err";
  gbody (greq [ user_media (media "other" "application/zip" (Some "UEs=") None) ]);

  case "g-media-upper";
  gbody (greq [ user_media (media "image" "IMAGE/PNG" (Some "AQID") None) ]);

  case "g-media-both-uri-data";
  gbody
    (greq
       [
         user_media
           (media "image" "image/png" (Some "AQID") (Some "https://x.test/a.png"));
       ]);

  case "g-body-system-join";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.system = [ "Be helpful."; "Second line." ];
    };

  case "g-body-system-empty-strings";
  gbody { (greq [ G.user_text "Hi" ]) with G.system = [ ""; "X" ] };

  case "g-body-generation";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.max_tokens = Some 100;
      temperature = Some 0.5;
      top_p = Some 0.25;
      seed = Some 7;
      stop = Some [ "END"; "STOP" ];
      tool_choice = Some G.Auto;
      options =
        {
          G.default_google_options with
          thinking_level = Some "high";
          thinking_summaries = Some "auto";
          service_tier = Some "flex";
          store = Some true;
          previous_interaction_id = Some "int_9";
        };
    };

  case "g-body-choice-none";
  gbody { (greq [ G.user_text "Hi" ]) with G.tool_choice = Some G.None_choice };

  case "g-body-choice-required";
  gbody { (greq [ G.user_text "Hi" ]) with G.tool_choice = Some G.Required };

  case "g-body-choice-function";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.tool_choice = Some (G.Function "read");
      tools = [ gtool "read" ];
    };

  case "g-body-topk-err";
  gbody { (greq [ G.user_text "Hi" ]) with G.top_k = Some 5 };

  case "g-body-freq-err";
  gbody { (greq [ G.user_text "Hi" ]) with G.frequency_penalty = Some 0.5 };

  case "g-body-presence-err";
  gbody { (greq [ G.user_text "Hi" ]) with G.presence_penalty = Some 0.1 };

  case "g-body-hosted-err";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.tools =
        [
          G.tool
            ~native:(parse "{\"google\":{\"type\":\"google_search\"}}")
            ~name:"google_search" ~description:"Search."
            (parse "{\"type\":\"object\"}");
        ];
    };

  case "g-body-tools-basic";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.tools = [ gtool "read"; gtool "edit" ];
    };

  case "g-body-empty-messages";
  gbody (greq []);

  case "g-body-user-empty";
  gbody (greq [ G.User [] ]);

  case "g-body-store-false";
  gbody
    {
      (greq [ G.user_text "Hi" ]) with
      G.options = { G.default_google_options with store = Some false };
    }

let google_system_cases () =
  case "g-sys-before-user";
  gbody
    {
      (greq_updating
         [
           G.user_text "One.";
           G.assistant_text "Done.";
           G.system_text "Reply in French.";
           G.user_text "Two.";
         ])
      with
      G.system = [ "Be helpful." ];
    };

  case "g-sys-after-user";
  gbody
    {
      (greq_updating
         [
           G.user_text "One.";
           G.assistant_text "Done.";
           G.user_text "Two.";
           G.system_text "Reply in French.";
         ])
      with
      G.system = [ "Be helpful." ];
    };

  case "g-sys-wrapped-fold";
  gbody
    {
      (greq
         [
           G.user_text "One.";
           G.assistant_text "Done.";
           G.system_text "Reply in French.";
           G.tools_update ~add:[ gtool "write" ] ~remove:[ "edit" ];
           G.user_text "Two.";
         ])
      with
      G.tools = [ gtool "read"; gtool "edit" ];
    };

  case "g-sys-tool-loop-placeholder";
  gbody
    {
      (greq_updating
         [
           G.user_text "Read a.txt.";
           call;
           result;
           G.system_text "Reply in French.";
         ])
      with
      G.tools = [ gtool "read" ];
    };

  case "g-sys-tool-loop-replay";
  gbody
    {
      (greq_updating
         [
           G.user_text "Read a.txt.";
           call;
           result;
           G.system_text "Reply in French.";
           G.assistant_text "Fini.";
         ])
      with
      G.tools = [ gtool "read" ];
    };

  case "g-sys-update-between-call-result";
  gbody
    {
      (greq_updating
         [
           G.user_text "Read a.txt.";
           call;
           G.system_text "Reply in French.";
           result;
         ])
      with
      G.tools = [ gtool "read" ];
    };

  case "g-sys-one-boundary-merges";
  gbody
    {
      (greq_updating
         [
           G.user_text "One.";
           call;
           result;
           G.system_text "Reply in French.";
           G.tools_update ~add:[ gtool "write" ] ~remove:[ "edit" ];
           G.system_text "Be brief.";
         ])
      with
      G.system = [ "Be helpful." ];
      tools = [ gtool "read"; gtool "edit" ];
    };

  case "g-sys-add-remove-redefine";
  gbody
    {
      (greq_updating
         [
           G.user_text "One.";
           G.assistant_text "A.";
           G.tools_update ~add:[ gtool "write" ] ~remove:[];
           G.user_text "Two.";
           G.assistant_text "B.";
           G.tools_update ~add:[ gtool_desc "edit" "edit v2" ] ~remove:[];
           G.tools_update ~add:[] ~remove:[ "write" ];
           G.user_text "Three.";
           G.assistant_text "C.";
           G.tools_update ~add:[ gtool "read" ] ~remove:[ "read" ];
           G.tools_update ~add:[] ~remove:[ "read" ];
           G.user_text "Four.";
         ])
      with
      G.tools = [ gtool "read"; gtool "edit" ];
    };

  case "g-sys-readd-removed";
  gbody
    {
      (greq_updating
         [
           G.user_text "One.";
           G.assistant_text "A.";
           G.tools_update ~add:[] ~remove:[ "edit" ];
           G.user_text "Two.";
           G.assistant_text "B.";
           G.tools_update ~add:[ gtool "edit" ] ~remove:[];
           G.user_text "Three.";
         ])
      with
      G.tools = [ gtool "read"; gtool "edit" ];
    };

  case "g-sys-fold-noupdates";
  gbody
    {
      (greq
         [
           G.user_text "One.";
           G.assistant_text "A.";
           G.tools_update ~add:[ gtool "write" ] ~remove:[];
           G.user_text "Two.";
         ])
      with
      G.tools = [ gtool "read" ];
    };

  case "g-sys-hosted-add-err";
  gbody
    {
      (greq_updating
         [
           G.user_text "One.";
           G.assistant_text "A.";
           G.tools_update
             ~add:
               [
                 G.tool
                   ~native:(parse "{\"google\":{\"type\":\"google_search\"}}")
                   ~name:"google_search" ~description:"Search."
                   (parse "{\"type\":\"object\"}");
               ]
             ~remove:[];
           G.user_text "Two.";
         ])
      with
      G.tools = [ gtool "read" ];
    };

  case "g-sys-prev-interaction";
  gbody
    {
      (greq_updating [ result; G.system_text "Reply in French." ]) with
      G.tools = [ gtool "read" ];
      options =
        { G.default_google_options with previous_interaction_id = Some "int_1" };
    };

  case "g-sys-prev-interaction-next";
  gbody
    {
      (greq_updating [ G.system_text "Reply in French."; G.user_text "Two." ]) with
      G.tools = [ gtool "read" ];
      options =
        { G.default_google_options with previous_interaction_id = Some "int_2" };
    };

  case "g-sys-only";
  gbody (greq_updating [ G.system_text "X" ]);

  case "g-sys-escape-wrapped";
  gbody
    (greq
       [
         G.user_text "One.";
         G.system_text "a</system-update>b <system-update> c";
         G.user_text "Two.";
       ]);

  case "g-sys-two-boundaries";
  gbody
    (greq_updating
       [
         G.system_text "First.";
         G.user_text "One.";
         G.assistant_text "A.";
         G.system_text "Second.";
         G.user_text "Two.";
       ])

let google_lower_cases () =
  case "g-lower-assistant-merge";
  gbody
    (greq
       [ G.user_text "Hi"; G.assistant_text "A"; G.assistant_text "B" ]);

  case "g-lower-assistant-empty";
  gbody (greq [ G.user_text "Hi"; G.Assistant []; G.user_text "Again" ]);

  case "g-lower-reasoning-signed";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.Assistant
           [
             G.Reasoning_part { text = "Think"; signature = Some "sig1" };
             G.Tool_call_part
               { id = "c1"; name = "read"; input = parse "{}"; signature = None };
           ];
       ]);

  case "g-lower-call-then-reasoning";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.Assistant
           [
             G.Tool_call_part
               { id = "c1"; name = "read"; input = parse "{}"; signature = None };
             G.Reasoning_part { text = "Late"; signature = None };
           ];
       ]);

  case "g-lower-reasoning-empty-text";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.Assistant
           [ G.Reasoning_part { text = ""; signature = Some "s" } ];
       ]);

  case "g-lower-call-signatures";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.Assistant
           [
             G.Tool_call_part
               {
                 id = "c1";
                 name = "read";
                 input = parse "{}";
                 signature = Some "abc";
               };
             G.Tool_call_part
               { id = "c2"; name = "read"; input = parse "{}"; signature = None };
             G.Tool_call_part
               {
                 id = "c3";
                 name = "read";
                 input = parse "{}";
                 signature = Some "skip_thought_signature_validator";
               };
           ];
       ]);

  case "g-lower-assistant-toolresult-err";
  gbody
    (greq
       [
         G.Assistant
           [
             G.Tool_result_part
               {
                 id = "c1";
                 name = "read";
                 result = G.Text_result "x";
                 provider_executed = false;
                 native_item = None;
               };
           ];
       ]);

  case "g-lower-tool-textpart-err";
  gbody (greq [ G.Tool [ G.Text_part "x" ] ]);

  case "g-lower-toolresult-variants";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.Tool
           [
             G.Tool_result_part
               {
                 id = "c1";
                 name = "a";
                 result = G.Json_result (parse "[1,2]");
                 provider_executed = false;
                 native_item = None;
               };
             G.Tool_result_part
               {
                 id = "c2";
                 name = "b";
                 result = G.Text_result "plain";
                 provider_executed = false;
                 native_item = None;
               };
             G.Tool_result_part
               {
                 id = "c3";
                 name = "c";
                 result = G.Error_result "boom";
                 provider_executed = false;
                 native_item = None;
               };
             G.Tool_result_part
               {
                 id = "c4";
                 name = "d";
                 result =
                   G.Content_result
                     [
                       G.Text_content "note";
                       G.Media_content
                         (media "image" "image/png" (Some "AQID") None);
                     ];
                 provider_executed = false;
                 native_item = None;
               };
             G.Tool_result_part
               {
                 id = "c5";
                 name = "e";
                 result = G.Json_result (parse "\"str\"");
                 provider_executed = false;
                 native_item = None;
               };
           ];
       ]);

  case "g-lower-user-content-mix";
  gbody
    (greq
       [
         G.User
           [
             G.Text_content "look";
             G.Media_content
               (media "image" "image/png" None (Some "https://x.test/i.png"));
             G.Text_content "end";
           ];
       ]);

  case "g-lower-assistant-media";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.Assistant
           [
             G.Text_part "see";
             G.Media_part (media "image" "image/png" (Some "AQID") None);
             G.Text_part "done";
           ];
       ]);

  case "g-lower-reasoning-only";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.Assistant [ G.Reasoning_part { text = "T"; signature = None } ];
       ]);

  case "g-lower-canonical-user";
  gbody
    (greq
       [
         G.user_of_canonical
           [
             Ai_core.Content_part.Text "hi";
             Ai_core.Content_part.Media
               {
                 asset =
                   {
                     Ai_core.Media.source =
                       Ai_core.Media.Bytes
                         { data = "rawbytes"; media_type = "image/png" };
                     media_type = "image/png";
                   };
                 filename = None;
                 native = None;
               };
           ];
       ]);

  case "g-lower-canonical-assistant";
  gbody
    (greq
       [
         G.user_text "Hi";
         G.assistant_of_canonical
           [
             Ai_core.Content_part.Text "yo";
             Ai_core.Content_part.Media
               {
                 asset =
                   {
                     Ai_core.Media.source =
                       Ai_core.Media.Url
                         {
                           url = "https://x.test/v.mp4";
                           media_type = None;
                           expires_at = None;
                         };
                     media_type = "video/mp4";
                   };
                 filename = Some "v.mp4";
                 native = None;
               };
           ];
       ]);

  case "g-lower-canonical-ref";
  gbody
    (greq
       [
         G.user_of_canonical
           [
             Ai_core.Content_part.Media
               {
                 asset =
                   {
                     Ai_core.Media.source =
                       Ai_core.Media.Ref
                         {
                           provider = "google";
                           id = "file_1";
                           media_type = None;
                         };
                     media_type = "application/pdf";
                   };
                 filename = None;
                 native = None;
               };
           ];
       ]);

  case "g-lower-canonical-base64";
  gbody
    (greq
       [
         G.user_of_canonical
           [
             Ai_core.Content_part.Media
               {
                 asset =
                   {
                     Ai_core.Media.source =
                       Ai_core.Media.Base64
                         { data = "AQID"; media_type = "audio/mpeg" };
                     media_type = "audio/mpeg";
                   };
                 filename = None;
                 native = None;
               };
           ];
       ])

(* ---------- google parser cases ---------- *)

let google_parse_cases () =
  case "g-parse-basic-text";
  google_sse
    [
      "{\"event_type\":\"interaction.created\",\"interaction\":{\"id\":\"int_1\"}}";
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"Done.\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"int_2\",\"status\":\"completed\"}}";
    ];

  case "g-parse-function-call";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"call_1\",\"name\":\"lookup\",\"arguments\":{\"query\":\"weather\"}}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"int_1\",\"status\":\"completed\"}}";
    ];

  case "g-parse-premature-eof";
  google_sse
    [
      "{\"event_type\":\"interaction.created\",\"interaction\":{\"id\":\"int_1\"}}";
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"Partial\"}}";
    ];

  case "g-parse-malformed-codes";
  List.iter
    (fun code ->
      google_sse
        [
          Printf.sprintf
            "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"failed\",\"errors\":[{\"code\":\"%s\",\"message\":\"Stopped: %s\"}]}}"
            code code;
        ];
      google_sse
        [
          Printf.sprintf
            "{\"event_type\":\"error\",\"error\":{\"code\":\"%s\",\"message\":\"Stream error: %s\"}}"
            code code;
        ])
    [
      "malformed_function_call";
      "malformed_tool_call";
      "unexpected_tool_call";
      "malformed_response";
    ];

  case "g-parse-invalid-codes";
  List.iter
    (fun code ->
      google_sse
        [
          Printf.sprintf
            "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"failed\",\"errors\":[{\"code\":\"%s\",\"message\":\"Rejected: %s\"}]}}"
            code code;
        ];
      google_sse
        [
          Printf.sprintf
            "{\"event_type\":\"error\",\"error\":{\"code\":\"%s\",\"message\":\"Stream rejected: %s\"}}"
            code code;
        ])
    [ "missing_thought_signature"; "too_many_tool_calls"; "no_image" ];

  case "g-parse-blocked-codes";
  List.iter
    (fun code ->
      google_sse
        [
          Printf.sprintf
            "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"failed\",\"errors\":[{\"code\":\"%s\",\"message\":\"Blocked: %s\"}]}}"
            code code;
        ];
      google_sse
        [
          Printf.sprintf
            "{\"event_type\":\"error\",\"error\":{\"code\":\"%s\",\"message\":\"Stream blocked: %s\"}}"
            code code;
        ])
    [
      "safety";
      "recitation";
      "prohibited_content";
      "spii";
      "blocklist";
      "image_safety";
      "image_prohibited_content";
      "image_recitation";
      "content_blocked";
    ];

  case "g-parse-plain-string-errors";
  google_sse
    [ "{\"event_type\":\"error\",\"error\":\"Rate limit exceeded, too many requests\"}" ];
  google_sse [ "{\"event_type\":\"error\",\"error\":\"prompt is too long\"}" ];
  google_sse [ "{\"event_type\":\"error\"}" ];
  google_sse [ "{\"event_type\":\"error\",\"error\":\"something broke\"}" ];
  google_sse
    [ "{\"event_type\":\"error\",\"error\":{\"code\":\"weird-code\",\"message\":\"  Boom  \"}}" ];
  google_sse [ "{\"event_type\":\"error\",\"error\":{\"code\":\"x\"}}" ];
  google_sse
    [ "{\"event_type\":\"error\",\"error\":{\"error_type\":\"quota_exceeded\",\"message\":\"quota gone\"}}" ];

  case "g-parse-annotation-delta";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"Hello \"}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text_annotation_delta\",\"annotations\":[{\"type\":\"url_citation\",\"url\":\"https://example.com\"}]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"world.\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"int_ann\",\"status\":\"completed\"}}";
    ];

  case "g-parse-unknown-delta";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"image\",\"mime_type\":\"image/png\",\"data\":\"AA==\"}}";
    ];

  case "g-parse-thought";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"thought\",\"summary\":[{\"type\":\"text\",\"text\":\"Plan.\"},{\"type\":\"text\",\"text\":\"\"},{\"type\":\"image\"}],\"signature\":\"sig0\"}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"thought_summary\",\"content\":{\"type\":\"text\",\"text\":\"More.\"}}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"thought_signature\",\"signature\":\"sig1\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"int_t\",\"status\":\"completed\"}}";
    ];

  case "g-parse-thought-signature-tool";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"c1\",\"name\":\"lookup\",\"signature\":\"first\"}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"thought_signature\",\"signature\":\"signed-tool\"}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"arguments_delta\",\"arguments\":\"{\\\"q\\\":1}\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-arguments-invalid-json";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"c1\",\"name\":\"lookup\"}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"arguments_delta\",\"arguments\":\"{bad\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-arguments-empty";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"c1\",\"name\":\"lookup\",\"arguments\":{}}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-arguments-object-start";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"c1\",\"name\":\"lookup\",\"arguments\":{\"a\":1}}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"arguments_delta\",\"arguments\":\"\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-arguments-whitespace";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"c1\",\"name\":\"lookup\"}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"arguments_delta\",\"arguments\":\"  \"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-unsupported-output";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[{\"type\":\"image\",\"data\":\"AA==\"}]}}";
    ];

  case "g-parse-unknown-step-type";
  google_sse
    [ "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"banana\"}}" ];

  case "g-parse-no-step-type";
  google_sse [ "{\"event_type\":\"step.start\",\"index\":0,\"step\":{}}" ];

  case "g-parse-function-call-no-id";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"name\":\"lookup\"}}";
    ];

  case "g-parse-function-call-no-name";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"c1\"}}";
    ];

  case "g-parse-delta-no-step";
  google_sse
    [
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"x\"}}";
    ];

  case "g-parse-stop-no-step";
  google_sse [ "{\"event_type\":\"step.stop\",\"index\":0}" ];

  case "g-parse-arguments-no-tool";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"arguments_delta\",\"arguments\":\"{}\"}}";
    ];

  case "g-parse-invalid-payloads";
  google_sse [ "not json" ];
  google_sse [ "{}" ];
  google_sse [ "[1,2]" ];
  google_sse [ "{\"event_type\":42}" ];

  case "g-parse-unknown-event";
  google_sse
    [
      "{\"event_type\":\"interaction.heartbeat\"}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-incomplete";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"cut\"}}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"incomplete\"}}";
    ];

  case "g-parse-requires-action";
  google_sse
    [
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_action\"}}";
    ];

  case "g-parse-weird-status";
  google_sse
    [
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"paused\"}}";
    ];

  case "g-parse-cancelled-noerrors";
  google_sse
    [
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"cancelled\"}}";
    ];

  case "g-parse-failed-multierror";
  google_sse
    [
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"failed\",\"errors\":[{\"code\":\"\",\"message\":\"  \"},{\"message\":\"Second\"},{\"code\":\"X1\",\"message\":\"First\"}]}}";
    ];

  case "g-parse-usage-full";
  google_sse
    [
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"int_u\",\"status\":\"completed\",\"usage\":{\"total_input_tokens\":100,\"total_cached_tokens\":30,\"total_output_tokens\":40,\"total_thought_tokens\":5,\"total_tokens\":145,\"raw_prompt_token\":90}}}";
    ];

  case "g-parse-usage-fractional";
  google_sse
    [
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\",\"usage\":{\"total_input_tokens\":10.9,\"total_output_tokens\":2.5}}}";
    ];

  case "g-parse-usage-status-update";
  google_sse
    [
      "{\"event_type\":\"interaction.status_update\",\"status\":\"in_progress\",\"usage\":{\"total_input_tokens\":7,\"total_output_tokens\":1}}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-requires-continuation-then-completed";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"One\"}}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\",\"usage\":{\"total_input_tokens\":10,\"total_output_tokens\":3}}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\", two\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\",\"usage\":{\"total_input_tokens\":17,\"total_output_tokens\":4}}}";
    ];

  case "g-parse-raw";
  google_sse ~include_raw:true
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"Done.\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"int_2\",\"status\":\"completed\"}}";
    ];

  case "g-parse-raw-error";
  google_sse ~include_raw:true
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"image\"}}";
    ];

  case "g-parse-start-text";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[{\"type\":\"text\",\"text\":\"Hi\"},{\"type\":\"text\",\"text\":\"\"},{\"type\":\"text\",\"text\":\" there\"}]}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-thought-no-summary";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"thought\",\"signature\":\"only\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-two-text-steps";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"text\",\"text\":\"A\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"step.start\",\"index\":1,\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"index\":1,\"delta\":{\"type\":\"text\",\"text\":\"B\"}}";
      "{\"event_type\":\"step.stop\",\"index\":1}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-index-defaults";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"step\":{\"type\":\"model_output\",\"content\":[]}}";
      "{\"event_type\":\"step.delta\",\"delta\":{\"type\":\"text\"}}";
      "{\"event_type\":\"step.stop\"}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-thought-summary-no-content";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"thought\"}}";
      "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"thought_summary\"}}";
      "{\"event_type\":\"step.stop\",\"index\":0}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-unfinished-tools-at-completed";
  google_sse
    [
      "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"c1\",\"name\":\"lookup\",\"arguments\":{\"q\":2}}}";
      "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}";
    ];

  case "g-parse-wrapper-premature";
  google_body_raw
    "data: {\"event_type\":\"interaction.created\",\"interaction\":{\"id\":\"int_1\"}}\n\n";

  case "g-parse-wrapper-ok";
  google_body_raw
    "data: {\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}\n\n";

  case "g-parse-wrapper-invalid";
  google_body_raw "data: nope\n\n";

  case "g-parse-empty-body";
  google_body_raw "";

  case "g-classify-probes";
  gerr
    (G.classify_failure ~message:"Too many requests" ~status:429 ());
  gerr
    (G.classify_failure ~message:"context length exceeded" ~status:400
       ~code:"context_length_exceeded" ());
  gerr
    (G.classify_failure ~message:"internal boom" ~status:500
       ~retry_after_ms:1500 ~body:"raw body" ());
  gerr (G.classify_failure ~message:"bad key" ~status:401 ());
  gerr (G.classify_failure ~message:"payload too large" ~status:413 ());
  gerr
    (G.classify_failure ~message:"quota exceeded" ~status:429
       ~code:"insufficient_quota" ());
  gerr
    (G.classify_failure ~message:"safety blocked" ~status:400
       ~code:"content_filter" ());
  gerr (G.make_error ~tag:"Provider" ~message:"x" ~problem:"incomplete-stream" ());
  gerr (G.make_error ~tag:"Provider" ~message:"x" ~problem:"internal" ());
  gerr (G.make_error ~tag:"Provider" ~message:"x" ~problem:"unknown" ());
  gerr (G.make_error ~tag:"Provider" ~message:"x" ~problem:"auth" ());
  gerr (G.invalid_request "nope");
  gerr (G.event_error "google-interactions" "bad event" "payload")

(* ---------- google continuation cases ---------- *)

let cont_request =
  {
    (greq [ G.user_text "Count." ]) with
    G.max_tokens = Some 66000;
    tools = [ gtool "lookup" ];
  }

let scripted responses =
  let bodies = ref [] in
  let queue = ref responses in
  let send body =
    bodies := !bodies @ [ body ];
    match !queue with
    | [] -> G.Frames []
    | [ last ] -> last
    | first :: rest ->
        queue := rest;
        first
  in
  (bodies, send)

let cont responses request =
  let bodies, send = scripted responses in
  let outcome = G.google_run_continuation ~send request in
  List.iter (fun b -> line ("sent|" ^ jtext b)) !bodies;
  match outcome with
  | Ok o -> events_print o.events
  | Error e -> gerr e

let start_text index =
  Printf.sprintf
    "{\"event_type\":\"step.start\",\"index\":%d,\"step\":{\"type\":\"model_output\"}}"
    index

let text_delta index value =
  Printf.sprintf
    "{\"event_type\":\"step.delta\",\"index\":%d,\"delta\":{\"type\":\"text\",\"text\":\"%s\"}}"
    index value

let checkpoint token =
  Printf.sprintf
    "{\"event_type\":\"interaction.status_update\",\"status\":\"in_progress\",\"continuation_token\":\"%s\"}"
    token

let completed = "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\"}}"

let continue_with token =
  G.Frames
    [
      Printf.sprintf
        "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\",\"continuation_token\":\"%s\"}}"
        token;
    ]

let google_cont_cases () =
  case "g-cont-joins-two-hops";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"thought\",\"summary\":[{\"type\":\"text\",\"text\":\"Plan.\"}],\"signature\":\"signed-thought\"}}";
          "{\"event_type\":\"step.stop\",\"index\":0}";
          start_text 1;
          text_delta 1 "One";
          "{\"event_type\":\"interaction.status_update\",\"status\":\"in_progress\",\"continuation_token\":\"older-checkpoint\",\"usage\":{\"total_input_tokens\":7,\"total_output_tokens\":1}}";
          text_delta 1 ", two";
          "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\",\"continuation_token\":\"next-hop\",\"usage\":{\"total_input_tokens\":10,\"total_cached_tokens\":3,\"total_output_tokens\":3,\"total_thought_tokens\":4,\"total_tokens\":17}}}";
        ];
      G.Frames
        [
          start_text 1;
          text_delta 1 ", three.";
          "{\"event_type\":\"step.stop\",\"index\":1}";
          "{\"event_type\":\"step.start\",\"index\":2,\"step\":{\"type\":\"function_call\",\"id\":\"call_1\",\"name\":\"lookup\",\"arguments\":{\"count\":3}}}";
          "{\"event_type\":\"step.delta\",\"index\":2,\"delta\":{\"type\":\"thought_signature\",\"signature\":\"signed-tool\"}}";
          "{\"event_type\":\"step.stop\",\"index\":2}";
          "{\"event_type\":\"interaction.completed\",\"interaction\":{\"id\":\"final-hop\",\"status\":\"completed\",\"usage\":{\"total_input_tokens\":17,\"total_cached_tokens\":10,\"total_output_tokens\":4,\"total_thought_tokens\":2,\"total_tokens\":23}}}";
        ];
    ]
    cont_request;

  case "g-cont-resumes-broken";
  cont
    [
      G.Disconnect
        ( [
            start_text 0;
            text_delta 0 "One";
            "{\"event_type\":\"interaction.status_update\",\"status\":\"in_progress\",\"continuation_token\":\"resume\",\"usage\":{\"total_input_tokens\":10,\"total_output_tokens\":1}}";
            "{\"event_type\":\"step.stop\",\"index\":0}";
          ],
          "connection reset" );
      G.Frames
        [
          start_text 0;
          text_delta 0 ", two.";
          "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"completed\",\"usage\":{\"total_input_tokens\":11,\"total_output_tokens\":2}}}";
        ];
    ]
    cont_request;

  case "g-cont-no-replay-visible";
  cont
    [
      G.Frames
        [
          start_text 0;
          text_delta 0 "One";
          checkpoint "stale";
          text_delta 0 ", two";
          checkpoint "stale";
        ];
    ]
    cont_request;

  case "g-cont-no-resume-tool-args";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"call_1\",\"name\":\"lookup\",\"arguments\":{}}}";
          checkpoint "stale";
          "{\"event_type\":\"step.delta\",\"index\":0,\"delta\":{\"type\":\"arguments_delta\",\"arguments\":\"{}\"}}";
        ];
    ]
    cont_request;

  case "g-cont-stored-status-update";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"interaction.status_update\",\"status\":\"requires_continuation\",\"continuation_token\":\"stored-token\",\"interaction_id\":\"hop-owner\"}";
          "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}";
        ];
      G.Frames [ completed ];
    ]
    {
      cont_request with
      G.options = { G.default_google_options with store = Some true };
    };

  case "g-cont-own-start-token";
  cont [ continue_with "repeat"; continue_with "repeat"; G.Frames [ completed ] ]
    cont_request;

  case "g-cont-reconnects-three";
  cont
    [
      continue_with "repeat";
      G.Disconnect ([], "first connection reset");
      G.Frames [];
      G.Disconnect ([], "last connection reset");
      G.Frames [];
      G.Frames [ completed ];
    ]
    cont_request;

  case "g-cont-budget-reset";
  cont
    [
      continue_with "first";
      G.Frames [];
      G.Frames [];
      G.Frames [];
      G.Frames [ checkpoint "new" ];
      G.Frames [];
      G.Frames [];
      G.Frames [];
      G.Frames [ completed ];
    ]
    cont_request;

  case "g-cont-http-error";
  cont
    [
      continue_with "next-hop";
      G.Http_error (429, "{\"error\":{\"message\":\"Too many requests\"}}");
      G.Frames [ completed ];
    ]
    cont_request;

  case "g-cont-http-error-first-hop";
  cont [ G.Http_error (500, "not json") ] cont_request;

  case "g-cont-http-error-multiline";
  cont
    [ G.Http_error (400, "{\"error\":{\"message\":\"line1\\nline2\"}}") ]
    cont_request;

  case "g-cont-http-error-code";
  cont
    [
      G.Http_error
        (401, "{\"error\":{\"message\":\"bad key\",\"code\":\"invalid_api_key\"}}");
    ]
    cont_request;

  case "g-cont-disconnect-no-token";
  cont [ G.Disconnect ([], "reset by peer") ] cont_request;

  case "g-cont-terminal-no-token";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}";
        ];
    ]
    cont_request;

  case "g-cont-step-error";
  cont
    [
      G.Frames
        [ "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"banana\"}}" ];
    ]
    cont_request;

  case "g-cont-empty-script";
  cont [] cont_request;

  case "g-cont-completed-first-hop";
  cont
    [
      G.Frames
        [
          start_text 0;
          text_delta 0 "hi";
          "{\"event_type\":\"step.stop\",\"index\":0}";
          completed;
        ];
    ]
    cont_request;

  case "g-cont-pending-tool-blocks";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"call_1\",\"name\":\"lookup\",\"arguments\":{}}}";
          checkpoint "t1";
        ];
    ]
    cont_request;

  case "g-cont-tool-then-checkpoint";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"function_call\",\"id\":\"call_1\",\"name\":\"lookup\",\"arguments\":{\"q\":1}}}";
          "{\"event_type\":\"step.stop\",\"index\":0}";
          checkpoint "t2";
        ];
      G.Frames
        [
          start_text 1;
          text_delta 1 "done";
          "{\"event_type\":\"step.stop\",\"index\":1}";
          completed;
        ];
    ]
    cont_request;

  case "g-cont-stored-owner-created";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"interaction.created\",\"interaction\":{\"id\":\"owner1\"}}";
          checkpoint "t1";
        ];
      G.Frames [ completed ];
    ]
    {
      cont_request with
      G.options = { G.default_google_options with store = Some true };
    };

  case "g-cont-unstored-keeps-input";
  cont [ G.Frames [ checkpoint "t1" ]; G.Frames [ completed ] ] cont_request;

  case "g-cont-body-err";
  cont [] { cont_request with G.top_k = Some 3 };

  case "g-cont-thought-across-hops";
  cont
    [
      G.Frames
        [
          "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"thought\",\"summary\":[{\"type\":\"text\",\"text\":\"Plan.\"}]}}";
          checkpoint "t1";
        ];
      G.Frames
        [
          "{\"event_type\":\"step.start\",\"index\":0,\"step\":{\"type\":\"thought\",\"summary\":[{\"type\":\"text\",\"text\":\"More.\"}]}}";
          "{\"event_type\":\"step.stop\",\"index\":0}";
          completed;
        ];
    ]
    cont_request;

  case "g-cont-open-text-across-hops";
  cont
    [
      G.Frames [ start_text 0; checkpoint "t1" ];
      G.Frames
        [
          start_text 0;
          text_delta 0 "after";
          "{\"event_type\":\"step.stop\",\"index\":0}";
          completed;
        ];
    ]
    cont_request

(* ---------- responses body cases ---------- *)

let rtool name =
  Provider_openai.make_tool ~name ~description:(name ^ " tool")
    ~input_schema:(parse "{\"type\":\"object\"}") ()

let rtool_schema name desc schema =
  Provider_openai.make_tool ~name ~description:desc ~input_schema:(parse schema) ()

let rreq messages = R.default_request ~provider:"openai" ~model:"gpt-test" messages

let rbody request = rresult (fun () -> R.body request)

let ruser text = Provider_openai.User text

let rassistant text =
  Provider_openai.Assistant
    { text; reasoning = None; reasoning_parts = []; tool_calls = [] }

let native_of json_text =
  match parse json_text with
  | Message.Object fields -> Some fields
  | _ -> None

let media_part media_type source filename native =
  Ai_core.Content_part.Media
    {
      asset = { Ai_core.Media.source; media_type };
      filename;
      native;
    }

let responses_body_cases () =
  case "r-body-basic";
  rbody (rreq [ ruser "Hello" ]);

  case "r-body-system";
  rbody
    {
      (rreq [ ruser "Hello" ]) with
      R.system = [ "You are terse."; "Be brief." ];
    };

  case "r-body-system-empty-string";
  rbody { (rreq [ ruser "Hello" ]) with R.system = [ "" ] };

  case "r-body-messages-mix";
  rbody
    (rreq
       [
         Provider_openai.System "sys";
         Provider_openai.System_update "upd";
         ruser "Hi";
         rassistant "Answer";
         Provider_openai.Tool_result { id = "c1"; content = "result text" };
         ruser "";
         rassistant "";
       ]);

  case "r-body-assistant-reasoning";
  rbody
    (rreq
       [
         ruser "Hi";
         Provider_openai.Assistant
           {
             text = "A";
             reasoning = Some "thinking hard";
             reasoning_parts = [];
             tool_calls = [];
           };
       ]);

  case "r-body-assistant-reasoning-empty";
  rbody
    (rreq
       [
         Provider_openai.Assistant
           { text = ""; reasoning = Some ""; reasoning_parts = []; tool_calls = [] };
       ]);

  case "r-body-reasoning-parts";
  rbody
    (rreq
       [
         ruser "Hi";
         Provider_openai.Assistant
           {
             text = "A";
             reasoning = None;
             reasoning_parts =
               [
                 ( "one",
                   native_of
                     "{\"openai\":{\"itemId\":\"rs_1\",\"reasoningEncryptedContent\":\"enc1\"}}" );
                 ( "two",
                   native_of
                     "{\"openai\":{\"itemId\":\"rs_1\",\"reasoningEncryptedContent\":null}}" );
                 ("", native_of "{\"openai\":{\"itemId\":\"rs_2\"}}");
                 ("three", None);
                 ( "",
                   native_of
                     "{\"openai\":{\"itemId\":\"rs_3\",\"reasoningEncryptedContent\":\"enc3\"}}" );
               ];
             tool_calls = [];
           };
       ]);

  case "r-body-reasoning-bad-ids";
  rbody
    (rreq
       [
         Provider_openai.Assistant
           {
             text = "";
             reasoning = None;
             reasoning_parts =
               [
                 ( "a",
                   native_of
                     "{\"openai\":{\"itemId\":\"nounderscore\",\"reasoningEncryptedContent\":\"e\"}}" );
                 ("b", native_of "{\"openai\":{\"itemId\":\"_lead\"}}");
                 ("c", native_of "{\"openai\":{\"itemId\":\"trail_\"}}");
                 ("d", native_of "{\"openai\":\"str\"}");
                 ("e", native_of "{\"other\":{\"itemId\":\"rs_9\"}}");
                 ( "f",
                   native_of
                     "{\"openai\":{\"itemId\":\"rs_5\",\"reasoningEncryptedContent\":42}}" );
               ];
             tool_calls = [];
           };
       ]);

  case "r-body-tool-calls";
  rbody
    {
      (rreq
         [
           ruser "Hi";
           Provider_openai.Assistant
             {
               text = "calling";
               reasoning = None;
               reasoning_parts = [];
               tool_calls =
                 [
                   {
                     Provider_openai.id = "c1";
                     name = "read";
                     input = parse "{\"path\":\"a.txt\"}";
                     native = None;
                   };
                   {
                     Provider_openai.id = "c2";
                     name = "read";
                     input = parse "{}";
                     native = native_of "{\"openai\":{\"itemId\":\"fc_9\"}}";
                   };
                   {
                     Provider_openai.id = "c3";
                     name = "read";
                     input = parse "{}";
                     native =
                       native_of "{\"openai\":{\"itemId\":\"fc_10\",\"custom\":true}}";
                   };
                 ];
             };
         ])
      with
      R.tools = [ rtool "read" ];
    };

  case "r-body-custom-tool-text";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:(Ai_freeform.Text (Some "input")) ();
        ];
      freeform_formats = [ "text" ];
    };

  case "r-body-custom-tool-lark";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:(Ai_freeform.Lark { grammar = "start: \"x\""; field = None })
            ();
        ];
      freeform_formats = [ "lark" ];
    };

  case "r-body-custom-tool-regex";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:
              (Ai_freeform.Regex { pattern = "[a-z]+"; field = Some "code" })
            ();
        ];
      freeform_formats = [ "regex" ];
    };

  case "r-body-custom-format-not-accepted";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:(Ai_freeform.Text None) ();
        ];
    };

  case "r-body-custom-options-schema";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"Apply a patch."
            ~input_schema:
              (parse
                 "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"},\"age\":{\"type\":\"integer\"},\"mode\":{\"type\":\"string\",\"enum\":[\"a\",\"b\"]}},\"required\":[\"name\"]}")
            ~freeform:(Ai_freeform.Text None) ();
        ];
      freeform_formats = [ "text" ];
    };

  case "r-body-custom-call";
  rbody
    {
      (rreq
         [
           ruser "Hi";
           Provider_openai.Assistant
             {
               text = "";
               reasoning = None;
               reasoning_parts = [];
               tool_calls =
                 [
                   {
                     Provider_openai.id = "c1";
                     name = "patch";
                     input = parse "{\"input\":\"hello\"}";
                     native =
                       native_of
                         "{\"openai\":{\"itemId\":\"ctc_1\",\"custom\":true}}";
                   };
                   {
                     Provider_openai.id = "c2";
                     name = "patch";
                     input = parse "{\"input\":\"world\"}";
                     native = native_of "{\"openai\":{\"itemId\":\"ctc_2\"}}";
                   };
                 ];
             };
         ])
      with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:(Ai_freeform.Text (Some "input")) ();
        ];
      freeform_formats = [ "text" ];
    };

  case "r-body-custom-call-options";
  rbody
    {
      (rreq
         [
           ruser "Hi";
           Provider_openai.Assistant
             {
               text = "";
               reasoning = None;
               reasoning_parts = [];
               tool_calls =
                 [
                   {
                     Provider_openai.id = "c1";
                     name = "patch";
                     input = parse "{\"name\":\"x\",\"age\":3,\"input\":\"body text\"}";
                     native =
                       native_of
                         "{\"openai\":{\"itemId\":\"ctc_1\",\"custom\":true}}";
                   };
                 ];
             };
         ])
      with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"Apply a patch."
            ~input_schema:
              (parse
                 "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"},\"age\":{\"type\":\"integer\"}},\"required\":[\"name\"]}")
            ~freeform:(Ai_freeform.Text None) ();
        ];
      freeform_formats = [ "text" ];
    };

  case "r-body-tool-async";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"read" ~description:"read tool"
            ~input_schema:(parse "{\"type\":\"object\"}") ~async_:true ();
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}") ~async_:false
            ~freeform:(Ai_freeform.Text None) ();
        ];
      freeform_formats = [ "text" ];
    };

  case "r-body-native-openai";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"search" ~description:"search tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:
              (parse
                 "{\"openai\":{\"type\":\"web_search\",\"search_context_size\":\"low\"}}")
            ();
        ];
    };

  case "r-body-native-alibaba-ok";
  rbody
    {
      (R.default_request ~provider:"alibaba" ~model:"qwen" [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"search" ~description:"search tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:(parse "{\"alibaba\":{\"type\":\"web_extractor\"}}") ();
        ];
    };

  case "r-body-native-alibaba-bad";
  rbody
    {
      (R.default_request ~provider:"alibaba" ~model:"qwen" [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"search" ~description:"search tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:(parse "{\"alibaba\":{\"type\":\"image_generation\"}}") ();
        ];
    };

  case "r-body-native-meta-ok";
  rbody
    {
      (R.default_request ~provider:"meta" ~model:"llama" [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"img" ~description:"img tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:(parse "{\"meta\":{\"type\":\"image_generation\"}}") ();
        ];
    };

  case "r-body-native-meta-bad";
  rbody
    {
      (R.default_request ~provider:"meta" ~model:"llama" [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"x" ~description:"x tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:(parse "{\"meta\":{\"type\":\"code_interpreter\"}}") ();
        ];
    };

  case "r-body-native-generic-err";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.native_tool_key = None;
      tools =
        [
          Provider_openai.make_tool ~name:"search" ~description:"search tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:(parse "{\"openai\":{\"type\":\"web_search\"}}") ();
        ];
    };

  case "r-body-native-missing-key";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"search" ~description:"search tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:(parse "{\"other\":{\"type\":\"web_search\"}}") ();
        ];
    };

  case "r-body-native-nonobj";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"search" ~description:"search tool"
            ~input_schema:(parse "{\"type\":\"object\"}") ~native:(parse "\"str\"")
            ();
        ];
    };

  case "r-body-tool-choice-set";
  List.iter
    (fun choice ->
      rbody
        {
          (rreq [ ruser "Hi" ]) with
          R.tools = [ rtool "read" ];
          tool_choice = Some choice;
        })
    [
      Provider_openai.Auto;
      Provider_openai.None_choice;
      Provider_openai.Required;
      Provider_openai.Function "read";
    ];

  case "r-body-tool-choice-custom";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:(Ai_freeform.Text None) ();
        ];
      freeform_formats = [ "text" ];
      tool_choice = Some (Provider_openai.Function "patch");
    };

  case "r-body-tool-choice-hosted";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.hosted_tools = [ parse "{\"type\":\"web_search\"}" ];
      tool_choice = Some (Provider_openai.Function "web_search");
    };

  case "r-body-tool-choice-unknown";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools = [ rtool "read" ];
      tool_choice = Some (Provider_openai.Function "nope");
    };

  case "r-body-tool-choice-no-tools";
  rbody { (rreq [ ruser "Hi" ]) with R.tool_choice = Some Provider_openai.Auto };

  case "r-body-allowed-tools";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools =
        [
          rtool "read";
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:(Ai_freeform.Text None) ();
        ];
      freeform_formats = [ "text" ];
      tool_choice = Some Provider_openai.Required;
      options =
        {
          R.default_options with
          allowed_tools = Some ("auto", [ "patch"; "read" ]);
        };
    };

  case "r-body-allowed-tools-empty";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tools = [ rtool "read" ];
      tool_choice = Some Provider_openai.Auto;
      options =
        { R.default_options with allowed_tools = Some ("auto", []) };
    };

  case "r-body-hosted-valid";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.hosted_tools =
        [
          parse "{\"type\":\"web_search\"}";
          parse
            "{\"type\":\"image_generation\",\"action\":\"edit\",\"background\":\"opaque\",\"input_fidelity\":\"high\",\"output_format\":\"webp\",\"quality\":\"low\",\"output_compression\":80,\"partial_images\":2,\"size\":\"1024x768\"}";
          parse "{\"type\":\"video_read\",\"execution\":\"server\"}";
        ];
    };

  case "r-body-hosted-invalid-set";
  List.iter
    (fun bad ->
      rbody { (rreq [ ruser "Hi" ]) with R.hosted_tools = [ parse bad ] })
    [
      "{\"type\":\"image_generation\",\"action\":\"delete\"}";
      "{\"type\":\"image_generation\",\"action\":42}";
      "{\"type\":\"image_generation\",\"background\":\"clear\"}";
      "{\"type\":\"image_generation\",\"input_fidelity\":\"mid\"}";
      "{\"type\":\"image_generation\",\"output_format\":\"gif\"}";
      "{\"type\":\"image_generation\",\"quality\":\"ultra\"}";
      "{\"type\":\"image_generation\",\"output_compression\":101}";
      "{\"type\":\"image_generation\",\"output_compression\":-1}";
      "{\"type\":\"image_generation\",\"output_compression\":1.5}";
      "{\"type\":\"image_generation\",\"partial_images\":-1}";
      "{\"type\":\"image_generation\",\"size\":\"10x\"}";
      "{\"type\":\"image_generation\",\"size\":\"0x5\"}";
      "{\"type\":\"image_generation\",\"size\":\"10X5\"}";
      "{\"type\":\"image_generation\",\"size\":42}";
      "{\"type\":\"video_read\",\"execution\":\"client\"}";
      "{\"type\":\"video_read\",\"execution\":42}";
    ];

  case "r-body-hosted-size-auto";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.hosted_tools =
        [
          parse
            "{\"type\":\"image_generation\",\"size\":\"auto\",\"output_compression\":0}";
        ];
    };

  case "r-body-declares-in-place";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tool_update_extension = true;
      tool_updates = [ "add" ];
      tools =
        [
          rtool "read";
          Provider_openai.make_tool ~name:"search" ~description:"search tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~native:(parse "{\"openai\":{\"type\":\"web_search\"}}") ();
        ];
    };

  case "r-body-declares-blocked-by-context-mgmt";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tool_update_extension = true;
      tool_updates = [ "add" ];
      context_management = [ None ];
      tools = [ rtool "read" ];
    };

  case "r-body-declares-remove-only";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.tool_update_extension = true;
      tool_updates = [ "remove" ];
      tools = [ rtool "read" ];
    };

  case "r-body-options-full";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.max_output_tokens = Some 500;
      temperature = Some 0.7;
      top_p = Some 0.9;
      presence_penalty = Some 0.1;
      frequency_penalty = Some 0.2;
      prompt_cache_key = Some "cache1";
      reasoning_mode = Some "pro";
      reasoning_context = Some "all_turns";
      options =
        {
          R.default_options with
          store = Some true;
          metadata = Some [ ("k1", "v1"); ("k2", "v2") ];
          safety_identifier = Some "user_1";
          include_obfuscation = Some true;
          top_logprobs = Some 3;
          reasoning_effort = Some "high";
          reasoning_summary = Some "detailed";
          include_ =
            Some [ "reasoning.encrypted_content"; "message.output_text.logprobs" ];
          text_verbosity = Some "low";
          service_tier = Some "flex";
          truncation = Some "auto";
          max_tool_calls = Some 4;
          parallel_tool_calls = Some false;
        };
    };

  case "r-body-include-empty";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.options =
        {
          R.default_options with
          include_ = Some [];
          include_obfuscation = Some false;
          metadata = Some [];
        };
    };

  case "r-body-reasoning-deadline";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.persistent_deadline = Some "2030-01-01T00:00:00Z";
      options =
        {
          R.default_options with
          reasoning_effort = Some "high";
          reasoning_summary = Some "auto";
        };
    };

  case "r-body-clock-filter";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.hosted_items =
        [
          parse "{\"type\":\"clock_call\",\"id\":\"clk_1\"}";
          parse "{\"type\":\"reasoning_deadline\",\"id\":\"rd_1\"}";
          parse "{\"type\":\"web_search_call\",\"id\":\"ws_1\"}";
          parse "\"plain\"";
          parse "{\"type\":42}";
        ];
    };

  case "r-body-clock-kept";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.persistent_deadline = Some "2030-01-01T00:00:00Z";
      hosted_items =
        [
          parse "{\"type\":\"clock_call\",\"id\":\"clk_1\"}";
          parse "{\"type\":\"current_time_reminder\",\"id\":\"ct_1\"}";
        ];
    };

  case "r-body-context-management";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.context_management = [ None; Some 5000 ];
    };

  case "r-body-configuration-merge";
  rbody
    (rreq
       [
         ruser "Hi";
         Provider_openai.Effort_update (Some "low");
         Provider_openai.Effort_update None;
         rassistant "A";
         Provider_openai.Effort_update (Some "high");
       ]);

  case "r-body-media-image";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "image/png"
               (Ai_core.Media.Bytes { data = "rawbytes"; media_type = "image/png" })
               None None;
           ];
       ]);

  case "r-body-media-image-detail";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "image/png"
               (Ai_core.Media.Base64 { data = "AQID"; media_type = "image/png" })
               None
               (Some (parse "{\"openai\":{\"detail\":\"low\"}}"));
             media_part "image/png"
               (Ai_core.Media.Base64 { data = "AQID"; media_type = "image/png" })
               None
               (Some (parse "{\"other\":{\"detail\":\"high\"}}"));
           ];
       ]);

  case "r-body-media-image-detail-bad";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "image/png"
               (Ai_core.Media.Base64 { data = "AQID"; media_type = "image/png" })
               None
               (Some (parse "{\"openai\":{\"detail\":42}}"));
           ];
       ]);

  case "r-body-media-video";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "video/mp4"
               (Ai_core.Media.Url
                  {
                    url = "https://x.test/v.mp4";
                    media_type = None;
                    expires_at = None;
                  })
               None None;
             media_part "video/mp4"
               (Ai_core.Media.Ref
                  { provider = "openai"; id = "file_9"; media_type = None })
               None None;
           ];
       ]);

  case "r-body-media-video-ref-other";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "video/mp4"
               (Ai_core.Media.Ref
                  { provider = "google"; id = "file_9"; media_type = None })
               None None;
           ];
       ]);

  case "r-body-media-audio";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "audio/wav"
               (Ai_core.Media.Bytes { data = "rawbytes"; media_type = "audio/wav" })
               None None;
           ];
       ]);

  case "r-body-media-files";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "application/pdf"
               (Ai_core.Media.Bytes
                  { data = "rawbytes"; media_type = "application/pdf" })
               None None;
             media_part "application/pdf"
               (Ai_core.Media.Url
                  {
                    url = "https://x.test/d.pdf";
                    media_type = None;
                    expires_at = None;
                  })
               None None;
             media_part "application/zip"
               (Ai_core.Media.Base64
                  { data = "UEs="; media_type = "application/zip" })
               None None;
             media_part "application/pdf"
               (Ai_core.Media.Base64
                  { data = "AQID"; media_type = "application/pdf" })
               (Some "named.pdf") None;
           ];
       ]);

  case "r-body-media-ref-image";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "image/png"
               (Ai_core.Media.Ref
                  { provider = "openai"; id = "file_1"; media_type = None })
               None None;
           ];
       ]);

  case "r-body-assistant-content-media";
  rbody
    (rreq
       [
         ruser "Hi";
         Provider_openai.Assistant_content
           [
             Ai_core.Content_part.Text "a";
             media_part "image/png"
               (Ai_core.Media.Base64 { data = "AQID"; media_type = "image/png" })
               None None;
             Ai_core.Content_part.Text "b";
           ];
       ]);

  case "r-body-compaction-replay";
  rbody
    (rreq
       [
         ruser "Hi";
         Provider_openai.Assistant_compaction
           {
             provider = "openai";
             id = Some "cmp_1";
             encrypted = Some "enc";
             text = None;
           };
       ]);

  case "r-body-compaction-mismatch";
  rbody
    (rreq
       [
         Provider_openai.Assistant_compaction
           {
             provider = "anthropic";
             id = Some "cmp_1";
             encrypted = Some "enc";
             text = None;
           };
       ]);

  case "r-body-compaction-no-encrypted";
  rbody
    (rreq
       [
         Provider_openai.Assistant_compaction
           { provider = "openai"; id = None; encrypted = None; text = Some "summary" };
       ]);

  case "r-body-tool-result-content";
  rbody
    (rreq
       [
         ruser "Hi";
         Provider_openai.Tool_result_content
           {
             id = "c1";
             content =
               [
                 Ai_core.Content_part.Text "note";
                 media_part "image/png"
                   (Ai_core.Media.Base64 { data = "AQID"; media_type = "image/png" })
                   None None;
               ];
           };
       ]);

  case "r-body-tool-result-custom-name";
  rbody
    {
      (rreq
         [
           ruser "Hi";
           Provider_openai.Assistant
             {
               text = "";
               reasoning = None;
               reasoning_parts = [];
               tool_calls =
                 [
                   {
                     Provider_openai.id = "c1";
                     name = "patch";
                     input = parse "{\"input\":\"x\"}";
                     native = None;
                   };
                 ];
             };
           Provider_openai.Tool_result { id = "c1"; content = "done" };
           Provider_openai.Tool_result { id = "c9"; content = "orphan" };
         ])
      with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
            ~input_schema:(parse "{\"type\":\"object\"}")
            ~freeform:(Ai_freeform.Text (Some "input")) ();
        ];
      freeform_formats = [ "text" ];
    };

  case "r-body-lower-conversation";
  rresult (fun () ->
      R.lower_conversation
        {
          (rreq [ ruser "Hi" ]) with
          R.system = [ "sys" ];
          tools = [ rtool "read" ];
          max_output_tokens = Some 10;
          options = { R.default_options with store = Some true };
        });

  case "r-body-hosted-items";
  rbody
    {
      (rreq [ ruser "Hi" ]) with
      R.hosted_items =
        [ parse "{\"type\":\"web_search_call\",\"id\":\"ws_1\",\"status\":\"completed\"}" ];
    };

  case "r-body-user-content-empty";
  rbody (rreq [ Provider_openai.User_content []; ruser "Hi" ]);

  case "r-body-custom-call-header";
  rbody
    {
      (rreq
         [
           ruser "Hi";
           Provider_openai.Assistant
             {
               text = "";
               reasoning = None;
               reasoning_parts = [];
               tool_calls =
                 [
                   {
                     Provider_openai.id = "c1";
                     name = "patch";
                     input = parse "{\"name\":\"x\",\"input\":\"body\"}";
                     native =
                       native_of
                         "{\"openai\":{\"itemId\":\"ctc_1\",\"custom\":true,\"header\":\"{\\\"name\\\":\\\"orig\\\"}\"}}";
                   };
                 ];
             };
         ])
      with
      R.tools =
        [
          Provider_openai.make_tool ~name:"patch" ~description:"Apply a patch."
            ~input_schema:
              (parse
                 "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}},\"required\":[\"name\"]}")
            ~freeform:(Ai_freeform.Text None) ();
        ];
      freeform_formats = [ "text" ];
    };

  case "r-body-media-uppercase";
  rbody
    (rreq
       [
         Provider_openai.User_content
           [
             media_part "IMAGE/PNG"
               (Ai_core.Media.Base64 { data = "AQID"; media_type = "IMAGE/PNG" })
               None None;
             media_part "image/png; charset=binary"
               (Ai_core.Media.Base64
                  { data = "AQID"; media_type = "image/png; charset=binary" })
               None None;
           ];
       ])

(* ---------- responses parser cases ---------- *)

let resp_sse ?metadata_key ?(include_raw = false) ?hosted ?(custom_tools = [])
    payloads =
  let parser =
    R.create_parser ?metadata_key ~include_raw ?hosted ~custom_tools ()
  in
  match Stream.parse_all (sse payloads) with
  | payload_list ->
      let rec go acc = function
        | [] -> events_print (List.rev acc)
        | p :: rest -> (
            match R.step parser p with
            | Ok events -> go (List.rev_append events acc) rest
            | Error e -> rerr e)
      in
      go [] payload_list
  | exception Stream.Framing_error message ->
      rerr (Provider_openai.framing_error message)

let custom_entries =
  R.custom_tools
    [
      Provider_openai.make_tool ~name:"patch" ~description:"patch tool"
        ~input_schema:(parse "{\"type\":\"object\"}")
        ~freeform:(Ai_freeform.Text (Some "input")) ();
    ]
    [ "text" ]

let custom_options_entries =
  R.custom_tools
    [
      Provider_openai.make_tool ~name:"patch" ~description:"Apply a patch."
        ~input_schema:
          (parse
             "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"},\"age\":{\"type\":\"integer\"}},\"required\":[\"name\"]}")
        ~freeform:(Ai_freeform.Text None) ();
    ]
    [ "text" ]

let responses_parse_cases () =
  case "r-parse-basic-text";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"Hel\"}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"lo\"}";
      "{\"type\":\"response.output_text.done\",\"item_id\":\"msg_1\",\"text\":\"Hello\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"content\":[{\"type\":\"output_text\",\"text\":\"Hello\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":{\"input_tokens\":10,\"output_tokens\":5,\"total_tokens\":15}}}";
    ];

  case "r-parse-text-done-only";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}";
      "{\"type\":\"response.output_text.done\",\"item_id\":\"msg_1\",\"text\":\"Full\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-refusal";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}";
      "{\"type\":\"response.refusal.delta\",\"item_id\":\"msg_1\",\"delta\":\"No\"}";
      "{\"type\":\"response.refusal.done\",\"item_id\":\"msg_1\",\"refusal\":\"No way\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-refusal-malformed";
  resp_sse [ "{\"type\":\"response.refusal.delta\",\"item_id\":\"msg_1\"}" ];
  resp_sse [ "{\"type\":\"response.refusal.done\",\"refusal\":\"x\"}" ];

  case "r-parse-reasoning-stream";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\"}}";
      "{\"type\":\"response.reasoning_summary_text.delta\",\"item_id\":\"rs_1\",\"delta\":\"Think\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Think more\"}],\"encrypted_content\":\"enc\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-reasoning-done-only";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"A\"},{\"type\":\"summary_text\",\"text\":\"B\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-reasoning-content";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"content\":[{\"type\":\"reasoning_text\",\"text\":\"deep\"},{\"type\":\"other\",\"text\":\"skip\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-reasoning-double-added";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\"}}";
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_2\"}}";
    ];

  case "r-parse-function-call";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"\"}}";
      "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_1\",\"delta\":\"{\\\"pa\"}";
      "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_1\",\"delta\":\"th\\\":\\\"a\\\"}\"}";
      "{\"type\":\"response.function_call_arguments.done\",\"item_id\":\"fc_1\",\"arguments\":\"{\\\"path\\\":\\\"a\\\"}\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\\\"a\\\"}\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-function-call-done-only";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"x\\\":1}\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-function-arguments-invalid";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{bad\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-function-arguments-empty";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-function-arguments-rewrite";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"\"}}";
      "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_1\",\"delta\":\"{\\\"a\\\":1}\"}";
      "{\"type\":\"response.function_call_arguments.done\",\"item_id\":\"fc_1\",\"arguments\":\"{\\\"b\\\":2}\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"b\\\":2}\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-custom-call";
  resp_sse ~custom_tools:custom_entries
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"\"}}";
      "{\"type\":\"response.custom_tool_call_input.delta\",\"item_id\":\"ctc_1\",\"delta\":\"hel\"}";
      "{\"type\":\"response.custom_tool_call_input.delta\",\"item_id\":\"ctc_1\",\"delta\":\"lo\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"hello\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-custom-override";
  resp_sse ~custom_tools:custom_entries
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"\"}}";
      "{\"type\":\"response.custom_tool_call_input.delta\",\"item_id\":\"ctc_1\",\"delta\":\"abc\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"xyz\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-custom-options";
  resp_sse ~custom_tools:custom_options_entries
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"\"}}";
      "{\"type\":\"response.custom_tool_call_input.delta\",\"item_id\":\"ctc_1\",\"delta\":\"{\\\"name\\\":\\\"x\\\",\\\"age\\\":3}\\nbody text\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"{\\\"name\\\":\\\"x\\\",\\\"age\\\":3}\\nbody text\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-web-search";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"ws_1\",\"action\":{\"query\":\"news\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-set";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"file_search_call\",\"id\":\"fs_1\",\"queries\":[\"a\",\"b\"]}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"code_interpreter_call\",\"id\":\"ci_1\",\"code\":\"print(1)\",\"container_id\":\"cont_1\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"mcp_call\",\"id\":\"mcp_1\",\"server_label\":\"srv\",\"name\":\"tool\",\"arguments\":\"{}\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_preview_call\",\"id\":\"wsp_1\",\"action\":{\"query\":\"q\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-computer-default-key";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"computer_call\",\"id\":\"comp_1\",\"action\":{\"type\":\"click\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-computer-openai-key";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"computer_call\",\"id\":\"comp_1\",\"action\":{\"type\":\"click\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-image";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"image_generation_call\",\"id\":\"ig_1\",\"result\":\"AQID\",\"output_format\":\"webp\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-image-bad-base64";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"image_generation_call\",\"id\":\"ig_1\",\"result\":\"!!!\"}}";
    ];

  case "r-parse-hosted-image-malformed";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"image_generation_call\",\"id\":\"ig_1\",\"result\":42}}";
    ];

  case "r-parse-hosted-image-error";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"image_generation_call\",\"id\":\"ig_1\",\"error\":{\"code\":\"x\",\"message\":\"failed\"}}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"image_generation_call\",\"id\":\"ig_2\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-video";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"video_read_call\",\"id\":\"vr_1\",\"url\":\"https://x.test/v.mp4\",\"start\":3}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"video_read_call_output\",\"id\":\"vro_1\",\"call_id\":\"vr_1\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"video_metadata_call\",\"id\":\"vm_1\",\"file_id\":\"f1\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-clock";
  resp_sse ~metadata_key:"openai"
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"reasoning_deadline\",\"id\":\"rd_1\",\"reason\":\"slow\",\"deadline\":\"2030-01-01T00:00:00Z\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"current_time_reminder\",\"id\":\"ct_1\",\"current_time\":\"2030-01-01T00:00:00Z\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"clock_call\",\"id\":\"clk_1\",\"call_id\":\"c1\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"clock_call_output\",\"id\":\"clko_1\",\"call_id\":\"c1\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-hosted-error-field";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"ws_1\",\"error\":{\"code\":\"x\"}}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"ws_2\",\"error\":null,\"action\":{}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-compaction";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"compaction\",\"id\":\"cmp_1\",\"encrypted_content\":\"enc\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"compaction\",\"id\":\"cmp_1\",\"encrypted_content\":\"enc\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-compaction-missing";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"compaction\",\"id\":\"cmp_1\"}}";
    ];

  case "r-parse-mint-ids";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"message\"}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"x\"}";
      "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"message\",\"content\":[{\"type\":\"output_text\",\"text\":\"x\"}]}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{}\"}}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"reasoning\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"t\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-missing-item-ids";
  resp_sse [ "{\"type\":\"response.output_text.delta\",\"delta\":\"x\"}" ];
  resp_sse [ "{\"type\":\"response.reasoning_summary_text.delta\",\"delta\":\"x\"}" ];
  resp_sse [ "{\"type\":\"response.function_call_arguments.delta\",\"delta\":\"x\"}" ];
  resp_sse [ "{\"type\":\"response.output_text.done\",\"text\":\"x\"}" ];
  resp_sse [ "{\"type\":\"response.custom_tool_call_input.delta\",\"delta\":\"x\"}" ];
  resp_sse [ "{\"type\":\"response.reasoning_summary_part.added\"}" ];

  case "r-parse-invalid-payloads";
  resp_sse [ "not json" ];
  resp_sse
    [
      "{}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];
  resp_sse [ "{\"error\":{\"message\":\"boom\",\"code\":\"x\"}}" ];
  resp_sse
    [
      "{\"type\":\"response.unknown_thing\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-failed";
  resp_sse
    [
      "{\"type\":\"response.failed\",\"response\":{\"id\":\"resp_1\",\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"slow down\"}},\"status_code\":429}";
    ];

  case "r-parse-error-event";
  resp_sse
    [ "{\"type\":\"error\",\"code\":\"server_error\",\"message\":\"oops\",\"status\":500}" ];
  resp_sse [ "{\"type\":\"error\"}" ];
  resp_sse [ "{\"type\":\"error\",\"error\":\"plain failure\"}" ];
  resp_sse [ "{\"type\":\"response.failed\",\"response\":{\"id\":\"resp_1\"}}" ];
  resp_sse [ "{\"type\":\"error\",\"message\":42,\"code\":7}" ];

  case "r-parse-completed-recovery";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"\"}}";
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_2\",\"call_id\":\"call_2\",\"name\":\"read\",\"arguments\":\"\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"output\":[{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"x\\\":1}\"}]}}";
    ];

  case "r-parse-incomplete-reasons";
  resp_sse
    [
      "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_1\",\"incomplete_details\":{\"reason\":\"max_output_tokens\"}}}";
    ];
  resp_sse
    [
      "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_1\",\"incomplete_details\":{\"reason\":\"content_filter\"}}}";
    ];
  resp_sse
    [
      "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_1\",\"incomplete_details\":{\"reason\":\"reasoning_deadline_exceeded\"}}}";
    ];
  resp_sse
    [
      "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_1\",\"incomplete_details\":{\"reason\":\"weird\"}}}";
    ];
  resp_sse [ "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_1\"}}" ];
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{}\"}}";
      "{\"type\":\"response.incomplete\",\"response\":{\"id\":\"resp_1\",\"incomplete_details\":{\"reason\":\"reasoning_deadline_exceeded\"}}}";
    ];

  case "r-parse-usage";
  resp_sse
    [
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":{\"input_tokens\":100,\"output_tokens\":40,\"input_tokens_details\":{\"cached_tokens\":30,\"cache_write_tokens\":5},\"output_tokens_details\":{\"reasoning_tokens\":7},\"total_tokens\":140}}}";
    ];
  resp_sse
    [
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":{\"input_tokens\":10,\"output_tokens\":4}}}";
    ];
  resp_sse
    [ "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":{}}}" ];
  resp_sse
    [
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":null}}";
    ];
  resp_sse
    [
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":{\"input_tokens\":10,\"output_tokens\":4,\"cost\":0.25}}}";
    ];
  resp_sse
    [
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":{\"input_tokens\":10,\"output_tokens\":4,\"copilot_usage\":{\"total_nano_aiu\":250000000}}}}";
    ];
  resp_sse
    [
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"usage\":{\"input_tokens\":10,\"input_tokens_details\":{\"cached_tokens\":30}}}}";
    ];

  case "r-parse-message-phase";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"phase\":\"commentary\"}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"A\"}";
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_2\",\"phase\":\"final_answer\"}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_2\",\"delta\":\"B\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"msg_2\",\"content\":[{\"type\":\"output_text\",\"text\":\"B\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-message-phase-invalid";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"phase\":42}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"A\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"phase\":null,\"content\":[{\"type\":\"output_text\",\"text\":\"A\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-inactive-deltas";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_9\",\"delta\":\"lost\"}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"kept\"}";
      "{\"type\":\"response.reasoning_summary_text.delta\",\"item_id\":\"rs_9\",\"delta\":\"lost\"}";
      "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_9\",\"delta\":\"{}\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-custom-input-done-ignored";
  resp_sse ~custom_tools:custom_entries
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"\"}}";
      "{\"type\":\"response.custom_tool_call_input.delta\",\"item_id\":\"ctc_1\",\"delta\":\"abc\"}";
      "{\"type\":\"response.custom_tool_call_input.done\",\"item_id\":\"ctc_1\",\"input\":\"abc\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_1\",\"call_id\":\"call_1\",\"name\":\"patch\",\"input\":\"abc\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-reasoning-noop-events";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\"}}";
      "{\"type\":\"response.reasoning_summary_part.added\",\"item_id\":\"rs_1\"}";
      "{\"type\":\"response.reasoning_summary_text.delta\",\"item_id\":\"rs_1\",\"delta\":\"T\"}";
      "{\"type\":\"response.reasoning_summary_text.done\",\"item_id\":\"rs_1\",\"text\":\"T\"}";
      "{\"type\":\"response.reasoning_summary_part.done\",\"item_id\":\"rs_1\"}";
      "{\"type\":\"response.reasoning_text.done\",\"item_id\":\"rs_1\",\"text\":\"T\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"T\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-raw";
  resp_sse ~include_raw:true
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"Hi\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-service-tier-native";
  resp_sse
    [
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\",\"service_tier\":\"flex\"}}";
    ];
  resp_sse
    [ "{\"type\":\"response.completed\",\"response\":{\"service_tier\":\"flex\"}}" ];
  resp_sse [ "{\"type\":\"response.completed\",\"response\":{}}" ];

  case "r-parse-custom-hosted-set";
  resp_sse ~hosted:[ "x_search_call" ]
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"x_search_call\",\"id\":\"xs_1\",\"action\":{\"query\":\"q\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-delta-output-index-ignored";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}";
      "{\"type\":\"response.output_text.delta\",\"output_index\":0,\"item_id\":\"wrong\",\"delta\":\"lost\"}";
      "{\"type\":\"response.output_text.delta\",\"output_index\":0,\"item_id\":\"msg_1\",\"delta\":\"kept\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-done-message-refusal-content";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"content\":[{\"type\":\"refusal\",\"refusal\":\"No\"}]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-done-message-empty-content";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\",\"content\":[]}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-two-tools-interleaved";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"a\",\"arguments\":\"\"}}";
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_2\",\"call_id\":\"call_2\",\"name\":\"b\",\"arguments\":\"\"}}";
      "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_2\",\"delta\":\"{\\\"y\\\":2}\"}";
      "{\"type\":\"response.function_call_arguments.delta\",\"item_id\":\"fc_1\",\"delta\":\"{\\\"x\\\":1}\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_2\",\"call_id\":\"call_2\",\"name\":\"b\",\"arguments\":\"{\\\"y\\\":2}\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-arguments-done-no-arguments";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"x\\\":1}\"}}";
      "{\"type\":\"response.function_call_arguments.done\",\"item_id\":\"fc_1\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-added-no-item";
  resp_sse
    [
      "{\"type\":\"response.output_item.added\"}";
      "{\"type\":\"response.output_item.done\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-function-no-call-id";
  resp_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"name\":\"read\",\"arguments\":\"{}\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}";
    ];

  case "r-parse-wrapper";
  (match
     R.parse_sse
       "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"resp_1\"}}\n\n"
   with
   | Ok events -> line ("ok|" ^ string_of_int (List.length events))
   | Error e -> rerr e);
  match R.parse_sse "data: nope\n\n" with
  | Ok events -> line ("ok|" ^ string_of_int (List.length events))
  | Error e -> rerr e

(* ---------- xai cases ---------- *)

let xai_sse ?(include_raw = false) payloads =
  match G.xai_parse_sse ~include_raw (sse payloads) with
  | Ok events -> events_print events
  | Error e -> gerr e

let xai_body request =
  match G.xai_body request with
  | Ok j -> body j
  | Error e -> gerr e
  | exception Failure m -> line ("raised|" ^ esc m)

let xai_req messages = G.default_xai_request ~model:"grok-4.6" messages

let xai_cases () =
  case "x-body-basic";
  xai_body (xai_req [ ruser "Hello" ]);

  case "x-body-optout";
  xai_body
    {
      (xai_req [ ruser "Hello" ]) with
      G.base =
        {
          (xai_req [ ruser "Hello" ]).base with
          R.options =
            {
              (xai_req [ ruser "Hello" ]).base.options with
              R.include_ = Some [];
            };
        };
    };

  case "x-body-topk-penalties";
  xai_body
    {
      (xai_req [ ruser "Hello" ]) with
      G.top_k = Some 20;
      base =
        {
          (xai_req [ ruser "Hello" ]).base with
          R.presence_penalty = Some 0.5;
          frequency_penalty = Some 0.5;
        };
    };

  case "x-body-minp";
  xai_body { (xai_req [ ruser "Hello" ]) with G.min_p = Some 0.1 };

  case "x-body-context-mgmt-err";
  xai_body { (xai_req [ ruser "Hello" ]) with G.context_management = true };

  case "x-body-hosted-replay";
  xai_body
    {
      (xai_req []) with
      G.hosted_replay =
        [
          parse
            "{\"type\":\"x_search_call\",\"id\":\"x_search_1\",\"status\":\"completed\",\"action\":{\"query\":\"news\"}}";
        ];
    };

  case "x-body-hosted-replay-mixed";
  xai_body
    {
      (xai_req []) with
      G.hosted_replay =
        [
          parse "{\"type\":\"web_search_call\",\"id\":\"ws_1\",\"status\":\"completed\"}";
          parse
            "{\"type\":\"image_generation_call\",\"id\":\"ig_1\",\"status\":\"completed\",\"result\":\"AQID\"}";
          parse
            "{\"type\":\"computer_call\",\"id\":\"computer_1\",\"status\":\"completed\"}";
        ];
    };

  case "x-body-hosted-replay-no-id";
  xai_body
    {
      (xai_req []) with
      G.hosted_replay =
        [
          parse "{\"type\":\"x_search_call\",\"status\":\"completed\"}";
          parse "{\"type\":\"message\",\"id\":\"msg_1\"}";
        ];
    };

  case "x-body-raised-passthrough";
  xai_body
    {
      (xai_req [ ruser "Hello" ]) with
      G.base =
        {
          (xai_req [ ruser "Hello" ]).base with
          R.tools = [ rtool "read" ];
          tool_choice = Some (Provider_openai.Function "nope");
        };
    };

  case "x-parse-reasoning";
  xai_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"reasoning\",\"id\":\"reasoning_1\"}}";
      "{\"type\":\"response.reasoning_summary_text.delta\",\"item_id\":\"reasoning_1\",\"summary_index\":0,\"delta\":\"Considering.\"}";
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"reasoning\",\"id\":\"reasoning_1\",\"encrypted_content\":\"opaque\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-reasoning-output-index";
  xai_sse
    [
      "{\"type\":\"response.output_item.added\",\"output_index\":3,\"item\":{\"type\":\"reasoning\",\"id\":\"reasoning_1\"}}";
      "{\"type\":\"response.reasoning_summary_text.delta\",\"output_index\":3,\"item_id\":\"wrong_reasoning\",\"summary_index\":0,\"delta\":\"Considering.\"}";
      "{\"type\":\"response.output_item.done\",\"output_index\":3,\"item\":{\"type\":\"reasoning\",\"id\":\"reasoning_1\",\"encrypted_content\":\"opaque\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-hosted-xsearch";
  xai_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"x_search_call\",\"id\":\"x_search_1\",\"status\":\"completed\",\"action\":{\"query\":\"news\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-hosted-image";
  xai_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"image_generation_call\",\"id\":\"ig_1\",\"status\":\"completed\",\"result\":\"AQID\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-hosted-web-search-inner";
  xai_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"ws_1\",\"action\":{\"query\":\"q\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-hosted-no-id";
  xai_sse
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"x_search_call\",\"action\":{\"query\":\"q\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-error-envelope";
  xai_sse
    [
      "{\"error\":{\"message\":\"Request validation error: {\\\"code\\\":\\\"400\\\",\\\"error\\\":\\\"Argument not supported: instructions and previous_response_id together\\\"}\",\"type\":\"api_error\"}}";
    ];

  case "x-parse-error-envelope-no-message";
  xai_sse [ "{\"error\":{\"type\":\"api_error\"}}" ];

  case "x-parse-error-typed";
  xai_sse
    [ "{\"type\":\"error\",\"code\":\"server_error\",\"message\":\"oops\",\"status\":500}" ];

  case "x-parse-inner-error-remap";
  xai_sse [ "not json" ];

  case "x-parse-raw";
  xai_sse ~include_raw:true
    [
      "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"x_search_call\",\"id\":\"x_search_1\",\"action\":{\"query\":\"news\"}}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-output-index-rewrite";
  xai_sse
    [
      "{\"type\":\"response.output_item.added\",\"output_index\":1,\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"\"}}";
      "{\"type\":\"response.function_call_arguments.delta\",\"output_index\":1,\"item_id\":\"wrong\",\"delta\":\"{\\\"x\\\":1}\"}";
      "{\"type\":\"response.output_item.done\",\"output_index\":1,\"item\":{\"type\":\"function_call\",\"id\":\"fc_1\",\"call_id\":\"call_1\",\"name\":\"read\",\"arguments\":\"{\\\"x\\\":1}\"}}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}";
    ];

  case "x-parse-basic-text";
  xai_sse
    [
      "{\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}";
      "{\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"Hi\"}";
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\",\"usage\":{\"input_tokens\":3,\"output_tokens\":2}}}";
    ];

  case "x-continuation-stored";
  let stored_request =
    {
      (xai_req [ ruser "First"; ruser "Second" ]) with
      G.base =
        {
          (xai_req [ ruser "First"; ruser "Second" ]).base with
          R.system = [ "You are terse." ];
          options =
            {
              (xai_req [ ruser "First"; ruser "Second" ]).base.options with
              R.store = Some true;
            };
        };
    }
  in
  (match G.xai_body stored_request with
   | Ok stored_body ->
       let new_input =
         [
           parse
             "{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Second\"}]}";
         ]
       in
       (match
          G.xai_continuation_body stored_body ~previous_response_id:"resp_1"
            ~new_input
        with
        | Some continued -> body continued
        | None -> line "none")
   | Error e -> gerr e);

  case "x-continuation-unstored";
  (match G.xai_body (xai_req [ ruser "First" ]) with
   | Ok unstored_body ->
       let new_input =
         [
           parse
             "{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Second\"}]}";
         ]
       in
       (match
          G.xai_continuation_body unstored_body ~previous_response_id:"resp_1"
            ~new_input
        with
        | Some continued -> body continued
        | None -> line "none")
   | Error e -> gerr e);

  case "x-continuation-edge";
  (match
     G.xai_continuation_body (parse "{}") ~previous_response_id:"resp_1"
       ~new_input:[]
   with
   | Some continued -> body continued
   | None -> line "none");
  (match
     G.xai_continuation_body (parse "[1,2]") ~previous_response_id:"resp_1"
       ~new_input:[]
   with
   | Some continued -> body continued
   | None -> line "none");
  (match
     G.xai_continuation_body
       (parse
          "{\"store\":true,\"instructions\":\"x\",\"input\":[],\"stream\":true,\"previous_response_id\":\"old\",\"model\":\"grok\"}")
       ~previous_response_id:"resp_2" ~new_input:[]
   with
   | Some continued -> body continued
   | None -> line "none");

  case "x-lower-media";
  let show = function Some j -> body j | None -> line "none" in
  show
    (G.xai_lower_media
       {
         G.kind = "video";
         media_type = "video/mp4";
         data = None;
         uri = Some "https://example.com/clip.mp4";
         filename = None;
       });
  show
    (G.xai_lower_media
       {
         G.kind = "video";
         media_type = "video/mp4";
         data = Some "AQID";
         uri = None;
         filename = Some "c.mp4";
       });
  show
    (G.xai_lower_media
       {
         G.kind = "image";
         media_type = "video/mp4";
         data = None;
         uri = Some "https://example.com/clip.mp4";
         filename = None;
       });
  show
    (G.xai_lower_media
       {
         G.kind = "video";
         media_type = "video/mp4";
         data = None;
         uri = None;
         filename = None;
       });

  case "x-parse-wrapper";
  (match
     G.xai_parse_sse
       "data: {\"type\":\"response.completed\",\"response\":{\"id\":\"response_1\"}}\n\n"
   with
   | Ok events -> line ("ok|" ^ string_of_int (List.length events))
   | Error e -> gerr e);
  match G.xai_parse_sse "data: nope\n\n" with
  | Ok events -> line ("ok|" ^ string_of_int (List.length events))
  | Error e -> gerr e

let () =
  case "identity";
  line ("adapter|" ^ G.google_adapter);
  line ("api|" ^ G.google_api_name);
  line ("path|" ^ G.google_path);
  line ("xai|" ^ G.xai_adapter);
  line ("xai-name|" ^ G.xai_name);
  google_body_cases ();
  google_system_cases ();
  google_lower_cases ();
  google_parse_cases ();
  google_cont_cases ();
  responses_body_cases ();
  responses_parse_cases ();
  xai_cases ();
  line "done"
