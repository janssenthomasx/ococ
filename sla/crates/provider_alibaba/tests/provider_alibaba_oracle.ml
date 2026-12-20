(* Oracle driver: real lib/provider_alibaba.ml against the
   mirror stubs in tests/stubs/. Prints canonical lines;
   provider_alibaba_harness.sla prints the same lines from
   the SLA port. Floats print as IEEE bits. *)

module P = Provider_alibaba

let esc s =
  let buf = Buffer.create (String.length s + 2) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let bits_hex f =
  let bits = Int64.bits_of_float f in
  let buf = Buffer.create 16 in
  for i = 15 downto 0 do
    let nibble =
      Int64.to_int
        (Int64.logand (Int64.shift_right_logical bits (4 * i)) 0xfL)
    in
    Buffer.add_char buf "0123456789abcdef".[nibble]
  done;
  Buffer.contents buf

let rec json_str = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f -> "f:" ^ bits_hex f
  | Message.String s -> "\"" ^ esc s ^ "\""
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_str items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> "\"" ^ esc k ^ "\":" ^ json_str v)
             fields)
      ^ "}"

let opt_str = function None -> "-" | Some s -> esc s
let opt_int = function None -> "-" | Some i -> string_of_int i
let opt_bool = function None -> "-" | Some b -> if b then "1" else "0"

let error_str (e : P.error) =
  String.concat "|"
    [
      esc e.message;
      esc e.problem;
      opt_int e.status;
      opt_str e.code;
      opt_int e.retry_after_ms;
      opt_str e.body;
      opt_str e.http;
      opt_str e.cause;
    ]

let result_json_str = function
  | Ok j -> "Ok " ^ json_str j
  | Error e -> "Err " ^ error_str e

let native_str = function
  | None -> "-"
  | Some pairs -> json_str (Message.Object pairs)

let event_str = function
  | Turn.Tool_call c ->
      "tool-call|" ^ esc c.id ^ "|" ^ esc c.name ^ "|" ^ opt_str c.namespace
      ^ "|" ^ json_str c.input ^ "|" ^ opt_bool c.providerExecuted ^ "|"
      ^ native_str c.native
  | Turn.Tool_result r ->
      "tool-result|" ^ esc r.id ^ "|" ^ esc r.name ^ "|"
      ^ opt_str r.namespace ^ "|" ^ json_str r.result ^ "|"
      ^ opt_bool r.providerExecuted ^ "|" ^ native_str r.native ^ "|"
      ^ native_str r.metadata
  | Turn.Raw j -> "raw|" ^ json_str j

let result_events_str = function
  | Ok events -> "Ok [" ^ String.concat ";" (List.map event_str events) ^ "]"
  | Error e -> "Err " ^ error_str e

let out label value = print_endline (label ^ " " ^ value)

let obj fields = Message.Object fields
let str s = Message.String s
let int i = Message.Int i
let bool b = Message.Bool b
let float f = Message.Float f
let arr items = Message.Array items

let tool name freeform : Provider_openai.tool =
  {
    name;
    description = "desc-" ^ name;
    input_schema = obj [ ("type", str "object") ];
    async_ = None;
    native = None;
    freeform;
  }

let call id name : Provider_openai.tool_call =
  { id; name; input = obj [ ("q", str id) ]; native = None }

let text_part s = Ai_core.Content_part.Text s

let media_part source media_type filename native =
  Ai_core.Content_part.Media
    { asset = { source; media_type }; filename; native }

let manual tool_hints system_hints message_hints :
    Ai_core.Cache_policy.manual =
  { tool_hints; system_hints; message_hints }

let hint ttl : Ai_core.Cache_policy.hint = { ttl }

let () =
  (* constants *)
  out "const"
    (String.concat "|"
       [
         P.provider_id; P.chat_adapter; P.messages_adapter;
         P.responses_adapter; P.responses_name; P.chat_api_name;
         P.messages_api_name; P.responses_api_name; P.chat_path;
         P.messages_path; P.responses_path;
         String.concat "," P.env_keys; P.max_tokens_field;
         P.reasoning_field; string_of_bool P.zai_tool_stream;
         string_of_bool P.tools_strict;
       ]);
  List.iter
    (fun model ->
      out ("cache-targets " ^ esc model)
        (match P.cache_targets model with
         | None -> "-"
         | Some xs -> String.concat "," xs))
    [ "qwen"; "QWEN3-coder"; "qwe"; "qwenx"; "xqwen"; ""; "QwEn-"; "qw" ];
  (* placement *)
  let placement label ?region ?workspace_id ?base_url () =
    out ("placement " ^ label)
      (match P.resolve_placement ?region ?workspace_id ?base_url () with
       | Ok p ->
           String.concat "|"
             [
               p.chat_base_url; p.messages_base_url; p.responses_base_url;
               p.image_base_url;
               P.base_url_of p "messages"; P.base_url_of p "responses";
               P.base_url_of p "chat"; P.base_url_of p "bogus";
               P.base_url_of p "";
             ]
       | Error e -> "Err " ^ error_str e)
  in
  placement "base" ~base_url:"https://example.test/v1" ();
  placement "base-wins" ~region:"nowhere" ~workspace_id:"ws"
    ~base_url:"" ();
  placement "intl" ~region:"ap-southeast-1" ();
  placement "beijing" ~region:"cn-beijing" ();
  placement "hongkong" ~region:"cn-hongkong" ();
  placement "us" ~region:"us-east-1" ();
  placement "ws-known" ~region:"cn-beijing" ~workspace_id:"ws42" ();
  placement "ws-unknown" ~region:"eu-west-1" ~workspace_id:"ws42" ();
  placement "unknown" ~region:"eu-west-1" ();
  placement "empty-region" ~region:"" ();
  placement "none" ();
  placement "ws-no-region" ~workspace_id:"ws42" ();
  (* auth *)
  let auth label ?api_key ?custom_header env =
    let getenv name = List.assoc_opt name env in
    let show headers =
      String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) headers)
    in
    out ("auth " ^ label)
      (show (P.auth_headers ?api_key ?custom_header ~getenv ())
      ^ " || "
      ^ show (P.messages_headers ?api_key ?custom_header ~getenv ()))
  in
  auth "custom" ~api_key:"k" ~custom_header:("x-key", "v")
    [ ("DASHSCOPE_API_KEY", "d") ];
  auth "explicit" ~api_key:"k" [ ("DASHSCOPE_API_KEY", "d") ];
  auth "explicit-empty" ~api_key:"" [ ("DASHSCOPE_API_KEY", "d") ];
  auth "dash" [ ("DASHSCOPE_API_KEY", "d"); ("ALIBABA_API_KEY", "a") ];
  auth "ali" [ ("ALIBABA_API_KEY", "a") ];
  auth "dash-empty" [ ("DASHSCOPE_API_KEY", ""); ("ALIBABA_API_KEY", "a") ];
  auth "both-empty" [ ("DASHSCOPE_API_KEY", ""); ("ALIBABA_API_KEY", "") ];
  auth "none" [];
  auth "custom-empty" ~custom_header:("", "") [];
  (* hosted tools *)
  List.iter
    (fun t ->
      out ("hosted " ^ P.hosted_tool_type t)
        (P.hosted_tool_description t ^ " "
        ^ json_str (P.hosted_tool_definition t)))
    [ P.Web_search; P.Web_extractor; P.Code_interpreter ];
  (* helpers *)
  List.iter
    (fun (budget, max_tokens) ->
      out
        (Printf.sprintf "fit %d %s" budget (opt_int max_tokens))
        (string_of_int (P.fit_thinking_budget budget max_tokens)))
    [
      (100, None); (100, Some 300); (100, Some 200); (100, Some 199);
      (1, Some 1); (0, Some 0); (-5, Some 10); (10, Some (-3));
      (3, Some 7); (4, Some 7);
    ];
  let opt_cases =
    [
      obj
        [
          ("b", bool true); ("i", int 7); ("f", float 1.5); ("fi", int 2);
          ("s", str "x"); ("o", obj [ ("k", int 1) ]); ("dup", int 1);
          ("dup", int 2);
        ];
      obj [ ("b", int 1); ("i", str "x"); ("f", str "x"); ("s", int 1);
            ("o", arr []) ];
      obj [];
      arr [];
      str "nope";
    ]
  in
  List.iteri
    (fun idx native ->
      let show label = function
        | Ok v -> label ^ "=Ok " ^ v
        | Error e -> label ^ "=Err " ^ error_str e
      in
      out
        (Printf.sprintf "opts %d" idx)
        (String.concat " "
           [
             show "b"
               (Result.map opt_bool (P.opt_bool native "b"));
             show "i" (Result.map opt_int (P.opt_int native "i"));
             show "f"
               (Result.map
                  (function None -> "-" | Some f -> bits_hex f)
                  (P.opt_float native "f"));
             show "fi"
               (Result.map
                  (function None -> "-" | Some f -> bits_hex f)
                  (P.opt_float native "fi"));
             show "s" (Result.map opt_str (P.opt_string native "s"));
             show "o"
               (Result.map
                  (function None -> "-" | Some j -> json_str j)
                  (P.opt_object native "o"));
             show "dup" (Result.map opt_int (P.opt_int native "dup"));
             show "missing" (Result.map opt_bool (P.opt_bool native "zz"));
           ]))
    opt_cases;
  out "set-field"
    (json_str
       (obj
          (P.set_field "b" (Some (int 9))
             [ ("a", int 1); ("b", int 2); ("c", int 3) ]))
    ^ " "
    ^ json_str (obj (P.set_field "b" None [ ("a", int 1) ]))
    ^ " "
    ^ json_str (obj (P.body_fields (obj [ ("a", int 1) ])))
    ^ " " ^ json_str (obj (P.body_fields (arr []))));
  List.iter
    (fun mt -> out ("audio-format " ^ esc mt) (P.audio_format mt))
    [ "audio/wav"; "audio/mpeg"; "wav"; "a/b/c"; ""; "/"; "audio/" ];
  (* chat bodies *)
  let chat label request = out ("chat " ^ label) (result_json_str (P.chat_body request)) in
  chat "default"
    (P.default_chat_request ~model:"qwen-plus"
       [ P.Chat_system "sys"; P.Chat_user "hi" ]);
  chat "empty" (P.default_chat_request ~model:"" []);
  let all_chat_messages =
    [
      P.Chat_system "s";
      P.Chat_system_update "su";
      P.Chat_user "u";
      P.Chat_user_audio { media_type = "audio/wav"; data = "AAA" };
      P.Chat_user_audio { media_type = "raw"; data = "BBB" };
      P.Chat_user_content
        [
          text_part "t1";
          media_part "url" "image/png" (Some "f.png")
            (Some (obj [ ("detail", str "low") ]));
        ];
      P.Chat_assistant
        {
          text = "ans";
          reasoning = Some "think";
          tool_calls = [ call "c1" "read"; call "c2" "write" ];
        };
      P.Chat_assistant { text = ""; reasoning = None; tool_calls = [] };
      P.Chat_assistant_content [ text_part "ac" ];
      P.Chat_assistant_compaction
        {
          provider = "alibaba";
          id = Some "cmp1";
          encrypted = Some "enc";
          text = None;
        };
      P.Chat_assistant_compaction
        { provider = "other"; id = None; encrypted = None; text = Some "sum" };
      P.Chat_tool_result { id = "c1"; content = "done" };
      P.Chat_tool_result_content { id = "c2"; content = [ text_part "r" ] };
      P.Chat_tool_result_content
        {
          id = "c3";
          content = [ media_part "bytes" "image/jpeg" None None; text_part "x" ];
        };
    ]
  in
  chat "all-messages"
    (P.default_chat_request ~model:"qwen-omni" all_chat_messages);
  chat "tools"
    {
      (P.default_chat_request ~model:"m" [ P.Chat_user "hi" ]) with
      tools =
        [
          tool "read" None;
          {
            (tool "patch" (Some "grammar")) with
            async_ = Some true;
            native = Some (obj [ ("alibaba", obj [ ("type", str "x") ]) ]);
          };
          tool "shell" (Some "grammar");
        ];
      tool_choice = Some (Provider_openai.Function "read");
      freeform_formats = [ "grammar" ];
      max_tokens = Some 512;
      temperature = Some 0.25;
      top_p = Some 0.9;
      top_k = Some 40;
    };
  List.iter
    (fun (label, choice) ->
      chat ("choice-" ^ label)
        {
          (P.default_chat_request ~model:"m" [ P.Chat_user "hi" ]) with
          tool_choice = choice;
        })
    [
      ("auto", Some Provider_openai.Auto);
      ("none", Some Provider_openai.None_choice);
      ("required", Some Provider_openai.Required);
      ("unset", None);
    ];
  chat "native-all"
    {
      (P.default_chat_request ~model:"m" [ P.Chat_user "hi" ]) with
      max_tokens = Some 100;
      disable_parallel_tool_use = Some true;
      native =
        obj
          [
            ("reasoningEffort", str "high");
            ("enableThinking", bool true);
            ("thinkingBudget", int 80);
            ("preserveThinking", bool false);
            ("clearThinking", bool true);
            ("thinking", obj [ ("type", str "enabled") ]);
            ("toolStream", bool true);
            ("parallelToolCalls", bool false);
            ("repetitionPenalty", float 1.1);
            ("responseFormat", obj [ ("type", str "json_object") ]);
            ("enableSearch", bool true);
            ("searchOptions", obj [ ("forced", bool true) ]);
          ];
    };
  chat "native-int-float"
    {
      (P.default_chat_request ~model:"m" [ P.Chat_user "hi" ]) with
      disable_parallel_tool_use = Some false;
      native = obj [ ("repetitionPenalty", int 2); ("thinking", obj []) ];
    };
  List.iter
    (fun (label, native) ->
      chat ("native-bad-" ^ label)
        {
          (P.default_chat_request ~model:"m" [ P.Chat_user "hi" ]) with
          native;
        })
    [
      ("effort", obj [ ("reasoningEffort", int 1) ]);
      ("enable", obj [ ("enableThinking", str "yes") ]);
      ("budget", obj [ ("thinkingBudget", float 1.5) ]);
      ("preserve", obj [ ("preserveThinking", int 0) ]);
      ("clear", obj [ ("clearThinking", int 0) ]);
      ("thinking", obj [ ("thinking", str "on") ]);
      ("thinking-type", obj [ ("thinking", obj [ ("type", int 3) ]) ]);
      ("toolstream", obj [ ("toolStream", int 1) ]);
      ("parallel", obj [ ("parallelToolCalls", int 1) ]);
      ("repetition", obj [ ("repetitionPenalty", str "x") ]);
      ("format", obj [ ("responseFormat", arr []) ]);
      ("search", obj [ ("enableSearch", int 1) ]);
      ("searchopts", obj [ ("searchOptions", bool true) ]);
      ("nonobject", arr []);
    ];
  chat "cache-manual"
    {
      (P.default_chat_request ~model:"qwen3"
         [
           P.Chat_system "s";
           P.Chat_user_audio { media_type = "audio/wav"; data = "A" };
           P.Chat_user "u";
           P.Chat_tool_result_content
             { id = "c"; content = [ media_part "url" "image/png" None None ] };
         ])
      with
      tools = [ tool "read" None ];
      cache = Some Ai_core.Cache_policy.Auto;
      cache_explicit =
        Some
          (Ai_core.Cache_policy.Explicit_targets
             { targets = [ "system"; "messages" ]; max_breakpoints = Some 4 });
      cache_manual =
        manual [ (0, hint (Some "1h")) ] [ (0, hint None) ]
          [
            ((0, 0), hint (Some "5m"));
            ((1, 0), hint None);
            ((3, 0), hint (Some "1h"));
          ];
    };
  chat "cache-explicit-last"
    {
      (P.default_chat_request ~model:"qwen3"
         [ P.Chat_user "a"; P.Chat_user "b" ])
      with
      cache =
        Some
          (Ai_core.Cache_policy.Object
             {
               tools = Some false;
               system = None;
               messages = Some (Some (Ai_core.Cache_policy.Tail 2));
               ttl = Some "1h";
             });
      cache_explicit =
        Some
          (Ai_core.Cache_policy.Explicit_targets
             { targets = [ "messages" ]; max_breakpoints = None });
    };
  chat "cache-none-policy"
    {
      (P.default_chat_request ~model:"m" [ P.Chat_user "a" ]) with
      cache = Some Ai_core.Cache_policy.None_policy;
      cache_explicit = Some Ai_core.Cache_policy.No_explicit;
    };
  (* direct lowering *)
  out "lower-chat"
    (json_str
       (P.lower_chat_message ~custom:[ "patch" ]
          (P.Chat_assistant
             { text = "t"; reasoning = None; tool_calls = [ call "c" "patch" ] })));
  out "lower-chat-cached-audio"
    (json_str
       (P.lower_chat_message_cached (Some (obj [ ("type", str "cache_control") ]))
          (P.Chat_user_audio { media_type = "audio/mp3"; data = "Z" })));
  out "lower-chat-messages-hoist"
    (json_str
       (arr
          (P.lower_chat_messages_cached None
             (P.Chat_tool_result_content
                {
                  id = "c";
                  content = [ media_part "ref" "application/pdf" None None ];
                }))));
  (* messages bodies *)
  let messages label request =
    out ("messages " ^ label) (result_json_str (P.messages_body request))
  in
  messages "default"
    (P.default_messages_request ~model:"qwen-plus" [ P.Messages_user "hi" ]);
  messages "empty" (P.default_messages_request ~model:"" []);
  let all_messages_messages =
    [
      P.Messages_system_update "su";
      P.Messages_user "u";
      P.Messages_user_content
        [ text_part "t"; media_part "url" "image/png" None None ];
      P.Messages_assistant
        {
          text = "ans";
          reasoning =
            [
              { P.text = "think1"; signature = Some "sig" };
              { P.text = "think2"; signature = None };
            ];
          tool_calls = [ call "c1" "read" ];
        };
      P.Messages_assistant { text = ""; reasoning = []; tool_calls = [] };
      P.Messages_assistant
        {
          text = "";
          reasoning = [ { P.text = "only"; signature = None } ];
          tool_calls = [ call "c2" "write" ];
        };
      P.Messages_assistant_content [ text_part "ac" ];
      P.Messages_assistant_compaction { provider = "alibaba"; text = Some "sum" };
      P.Messages_assistant_compaction { provider = "other"; text = None };
      P.Messages_tool_result { id = "c1"; content = "done"; is_error = false };
      P.Messages_tool_result { id = "c2"; content = "bad"; is_error = true };
      P.Messages_tool_result_content
        { id = "c3"; content = [ text_part "r" ]; is_error = true };
    ]
  in
  messages "all"
    {
      (P.default_messages_request ~model:"qwen-max" all_messages_messages)
      with
      system = [ "sys1"; "sys2" ];
      tools = [ tool "read" None ];
      tool_choice = Some (Provider_anthropic.Tool "read");
      max_tokens = Some 1024;
      temperature = Some 0.5;
      top_p = Some 0.95;
      top_k = Some 20;
    };
  List.iter
    (fun (label, choice) ->
      messages ("choice-" ^ label)
        {
          (P.default_messages_request ~model:"m" [ P.Messages_user "hi" ])
          with
          tool_choice = choice;
        })
    [
      ("auto", Some Provider_anthropic.Auto);
      ("any", Some Provider_anthropic.Any);
      ("none", Some Provider_anthropic.None_choice);
      ("unset", None);
    ];
  messages "native-thinking"
    {
      (P.default_messages_request ~model:"m" [ P.Messages_user "hi" ]) with
      max_tokens = Some 100;
      native =
        obj
          [
            ("effort", str "max");
            ( "thinking",
              obj [ ("type", str "enabled"); ("budgetTokens", int 80) ] );
          ];
    };
  messages "native-thinking-snake"
    {
      (P.default_messages_request ~model:"m" [ P.Messages_user "hi" ]) with
      native =
        obj
          [
            ( "thinking",
              obj [ ("type", str "enabled"); ("budget_tokens", int 99999) ] );
          ];
    };
  messages "native-thinking-both"
    {
      (P.default_messages_request ~model:"m" [ P.Messages_user "hi" ]) with
      max_tokens = Some 10;
      native =
        obj
          [
            ( "thinking",
              obj
                [
                  ("type", str "adaptive");
                  ("budgetTokens", int 3);
                  ("budget_tokens", int 9);
                ] );
          ];
    };
  messages "native-thinking-no-type"
    {
      (P.default_messages_request ~model:"m" [ P.Messages_user "hi" ]) with
      native = obj [ ("thinking", obj [ ("budgetTokens", int 5) ]) ];
    };
  List.iter
    (fun (label, native) ->
      messages ("native-bad-" ^ label)
        {
          (P.default_messages_request ~model:"m" [ P.Messages_user "hi" ])
          with
          native;
        })
    [
      ("effort", obj [ ("effort", int 1) ]);
      ("thinking", obj [ ("thinking", str "on") ]);
      ("thinking-type", obj [ ("thinking", obj [ ("type", bool true) ]) ]);
      ("budget", obj [ ("thinking", obj [ ("budgetTokens", str "x") ]) ]);
      ("budget-snake", obj [ ("thinking", obj [ ("budget_tokens", float 1.5) ]) ]);
    ];
  messages "cache-assistant"
    {
      (P.default_messages_request ~model:"qwen3"
         [
           P.Messages_user "u";
           P.Messages_assistant
             {
               text = "ans";
               reasoning = [ { P.text = "t"; signature = None } ];
               tool_calls = [ call "c1" "read"; call "c2" "write" ];
             };
           P.Messages_assistant
             { text = "plain"; reasoning = []; tool_calls = [ call "c3" "x" ] };
         ])
      with
      system = [ "sys" ];
      tools = [ tool "read" None ];
      cache_manual =
        manual [ (0, hint None) ] [ (0, hint (Some "1h")) ]
          [
            ((0, 2), hint (Some "5m"));
            ((1, 1), hint (Some "1h"));
            ((1, 3), hint None);
            ((2, 0), hint (Some "5m"));
            ((2, 1), hint None);
          ];
    };
  messages "cache-explicit"
    {
      (P.default_messages_request ~model:"qwen3"
         [ P.Messages_user "a"; P.Messages_user "b" ])
      with
      cache_explicit =
        Some
          (Ai_core.Cache_policy.Explicit_targets
             { targets = [ "system"; "messages" ]; max_breakpoints = None });
    };
  out "lower-messages-direct"
    (json_str
       (P._lower_messages_message
          (P.Messages_assistant
             {
               text = "a";
               reasoning = [ { P.text = "t"; signature = None } ];
               tool_calls = [ call "c" "read" ];
             })));
  (* responses bodies *)
  let responses label request =
    out ("responses " ^ label) (result_json_str (P.responses_body request))
  in
  responses "default-empty"
    (P.default_responses_request ~model:"qwen-plus" []);
  responses "default"
    (P.default_responses_request ~model:"qwen-plus"
       [ Provider_openai.User "hi" ]);
  responses "hosted-tools"
    {
      (P.default_responses_request ~model:"m" [ Provider_openai.User "hi" ])
      with
      hosted_tools = [ P.Web_search; P.Web_extractor; P.Code_interpreter ];
    };
  responses "hosted-tools-existing"
    (let base =
       P.default_responses_request ~model:"m" [ Provider_openai.User "hi" ]
     in
     {
       base with
       base =
         {
           base.base with
           tools = [ tool "read" None ];
           tool_choice = Some (Provider_openai.Function "read");
           system = [ "sys" ];
           max_output_tokens = Some 777;
           temperature = Some 0.125;
           options =
             { store = Some true; reasoning_effort = Some "low";
               service_tier = Some "flex" };
         };
       hosted_tools = [ P.Web_search ];
       hosted_items = [ obj [ ("type", str "web_search_call"); ("id", str "h1") ] ];
       native =
         obj
           [
             ("reasoningEffort", str "high");
             ("enableThinking", bool true);
             ("previousResponseId", str "resp_1");
             ("conversation", str "conv_1");
           ];
     });
  responses "hosted-items-no-input"
    {
      (P.default_responses_request ~model:"m" []) with
      hosted_items = [ obj [ ("type", str "web_extractor_call") ]; int 3 ];
      hosted_tools = [ P.Web_extractor ];
    };
  List.iter
    (fun (label, choice) ->
      responses ("choice-" ^ label)
        (let base =
           P.default_responses_request ~model:"m" [ Provider_openai.User "hi" ]
         in
         { base with base = { base.base with tool_choice = choice } }))
    [
      ("auto", Some Provider_openai.Auto);
      ("none", Some Provider_openai.None_choice);
      ("required", Some Provider_openai.Required);
      ("function", Some (Provider_openai.Function "search"));
    ];
  responses "native-store"
    {
      (P.default_responses_request ~model:"m" [ Provider_openai.User "hi" ])
      with
      native = obj [ ("store", bool false) ];
    };
  List.iter
    (fun (label, native) ->
      responses ("native-bad-" ^ label)
        {
          (P.default_responses_request ~model:"m" [ Provider_openai.User "hi" ])
          with
          native;
        })
    [
      ("effort", obj [ ("reasoningEffort", bool true) ]);
      ("thinking", obj [ ("enableThinking", int 1) ]);
      ("store", obj [ ("store", str "yes") ]);
      ("prev", obj [ ("previousResponseId", int 4) ]);
      ("conv", obj [ ("conversation", arr []) ]);
    ];
  (* chat SSE *)
  let chat_sse label ?include_raw body =
    out ("chat-sse " ^ label)
      (result_events_str (P.parse_chat_sse ?include_raw body))
  in
  chat_sse "empty" "";
  chat_sse "done" "data: hello\n\ndata: [DONE]\n\n";
  chat_sse "no-done" "data: hello\n\n";
  chat_sse "finish-done" "data: FINISH\n\ndata: [DONE]\n\n";
  chat_sse "finish-no-done" "data: FINISH\n\n";
  chat_sse "err" "data: ERR\n\n";
  chat_sse "err-after" "data: ok\n\ndata: ERR\n\ndata: later\n\n";
  chat_sse "done-first" "data: [DONE]\n\ndata: later\n\n";
  chat_sse "raw-done" ~include_raw:true "data: hello\n\ndata: [DONE]\n\n";
  chat_sse "raw-no-done" ~include_raw:true "data: hello\n\n";
  chat_sse "multi-data" "data: line1\ndata: line2\n\n";
  chat_sse "drops" "data: null\n\ndata: : keepalive\n\ndata: real\n\ndata: [DONE]\n\n";
  chat_sse "incomplete" "data: hello\n\ndata: trailing";
  chat_sse "crlf" "data: hello\r\n\r\ndata: [DONE]\r\n\r\n";
  chat_sse "frame-error" "data: hello\n\nFRAME-ERROR\n";
  chat_sse "no-space" "data:hello\n\ndata:[DONE]\n\n";
  chat_sse "junk-lines" ": comment\nevent: message\ndata: hi\n\n\n";
  (* messages framing + SSE *)
  let frames label body =
    out ("frames " ^ label)
      (String.concat ";"
         (List.map
            (fun (event, payload) ->
              opt_str event ^ "=" ^ esc payload)
            (P.parse_sse_frames body)))
  in
  frames "basic" "event: message_start\ndata: {\"a\":1}\n\ndata: plain\n\n";
  frames "crlf-trim" "event:  ping \r\ndata:   spaced  \r\n\r\n";
  frames "multi" "data: a\ndata: b\nevent: late\n\n";
  frames "no-trailing" "event: x\ndata: y";
  frames "event-no-data" "event: ping\n\ndata: z\n\n";
  frames "junk" "retry: 100\n: comment\ndata:z\n\n";
  frames "empty" "";
  frames "blank-only" "\n\n\n";
  let messages_sse label ?include_raw body =
    out ("messages-sse " ^ label)
      (result_events_str (P.parse_messages_sse ?include_raw body))
  in
  messages_sse "known"
    "event: message_start\ndata: a\n\nevent: ping\ndata: b\n\nevent: message_stop\ndata: c\n\n";
  messages_sse "unknown" "event: bogus\ndata: a\n\nevent: error\ndata: b\n\n";
  messages_sse "no-event" "data: a\n\ndata: b\n\n";
  messages_sse "err-known" "event: message_delta\ndata: ERR\n\n";
  messages_sse "err-unknown" "event: bogus\ndata: ERR\n\ndata: ok\n\n";
  messages_sse "raw" ~include_raw:true "event: content_block_delta\ndata: x\n\n";
  messages_sse "all-known"
    (String.concat ""
       (List.map
          (fun e -> "event: " ^ e ^ "\ndata: " ^ e ^ "\n\n")
          [
            "message_start"; "content_block_start"; "content_block_delta";
            "content_block_stop"; "message_delta"; "message_stop"; "ping";
            "error";
          ]));
  (* hosted items *)
  let hosted_item label item =
    out ("hosted-item " ^ label)
      (match P.hosted_item_events item with
       | None -> "-"
       | Some events -> String.concat ";" (List.map event_str events))
  in
  hosted_item "search"
    (obj
       [
         ("type", str "web_search_call");
         ("id", str "s1");
         ("action", obj [ ("query", str "qwen") ]);
       ]);
  hosted_item "search-no-action"
    (obj [ ("type", str "web_search_call"); ("id", str "s2") ]);
  hosted_item "code"
    (obj
       [
         ("type", str "code_interpreter_call");
         ("id", str "c1");
         ("container_id", str "box");
         ("code", str "print(1)");
       ]);
  hosted_item "code-only"
    (obj
       [
         ("type", str "code_interpreter_call");
         ("code", str "x=1");
       ]);
  hosted_item "code-neither" (obj [ ("type", str "code_interpreter_call") ]);
  hosted_item "extractor"
    (obj
       [
         ("type", str "web_extractor_call");
         ("id", str "e1");
         ("urls", arr [ str "https://a.test"; str "https://b.test" ]);
         ("goal", str "summarize");
       ]);
  hosted_item "extractor-urls"
    (obj [ ("type", str "web_extractor_call"); ("urls", arr []) ]);
  hosted_item "extractor-goal"
    (obj [ ("type", str "web_extractor_call"); ("goal", str "g") ]);
  hosted_item "extractor-neither" (obj [ ("type", str "web_extractor_call") ]);
  hosted_item "unknown" (obj [ ("type", str "function_call"); ("id", str "f") ]);
  hosted_item "no-type" (obj [ ("id", str "x") ]);
  hosted_item "error-null"
    (obj
       [
         ("type", str "web_search_call");
         ("id", str "s3");
         ("error", Message.Null);
       ]);
  hosted_item "error-obj"
    (obj
       [
         ("type", str "web_search_call");
         ("id", str "s4");
         ("error", obj [ ("message", str "boom") ]);
       ]);
  hosted_item "error-str"
    (obj
       [
         ("type", str "code_interpreter_call");
         ("id", str "c9");
         ("error", str "bad");
       ]);
  hosted_item "non-object" (arr []);
  hosted_item "id-nonstring"
    (obj [ ("type", str "web_search_call"); ("id", int 5) ]);
  (* responses SSE *)
  let responses_sse label ?include_raw ?custom_tools body =
    out ("responses-sse " ^ label)
      (result_events_str
         (P.parse_responses_sse ?include_raw ?custom_tools body))
  in
  responses_sse "plain" "data: hello\n\ndata: world\n\n";
  responses_sse "hosted"
    "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"s1\",\"action\":{\"query\":\"q\"}}}\n\n";
  responses_sse "hosted-extractor"
    "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_extractor_call\",\"id\":\"e1\",\"urls\":[\"u\"],\"goal\":\"g\"}}\n\n";
  responses_sse "done-nonhosted"
    "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\",\"id\":\"m1\"}}\n\n";
  responses_sse "done-no-item"
    "data: {\"type\":\"response.output_item.done\"}\n\n";
  responses_sse "other-type" "data: {\"type\":\"response.created\",\"id\":\"r1\"}\n\n";
  responses_sse "bad-json" "data: {not json\n\n";
  responses_sse "err" "data: ok\n\ndata: ERR\n\ndata: later\n\n";
  responses_sse "raw-hosted" ~include_raw:true
    "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"code_interpreter_call\",\"id\":\"c1\",\"code\":\"x\"}}\n\n";
  responses_sse "raw-plain" ~include_raw:true "data: hello\n\n";
  responses_sse "custom" ~custom_tools:[ "patch"; "shell" ] "data: hello\n\n";
  responses_sse "done-dropped" "data: hello\n\ndata: [DONE]\n\ndata: later\n\n";
  responses_sse "frame-error" "data: hello\n\nFRAME-ERROR\n";
  responses_sse "unicode"
    "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"s\\u00e9\",\"action\":{\"query\":\"a\\ud83d\\ude00b\\ud800c\"}}}\n\n";
  responses_sse "numbers"
    "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_extractor_call\",\"id\":\"e\",\"urls\":[1,1.5,1e3,-2]}}\n\n";
  (* direct responses_step threading *)
  let parser = P.create_responses_parser ~custom_tools:[ "patch" ] () in
  out "responses-step-1"
    (result_events_str (P.responses_step parser "hello"));
  out "responses-step-2"
    (result_events_str
       (P.responses_step parser
          "{\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"s\"}}"));
  out "responses-step-3" (result_events_str (P.responses_step parser "ERR"));
  let parser_raw = P.create_responses_parser ~include_raw:true () in
  out "responses-step-raw"
    (result_events_str (P.responses_step parser_raw "[DONE]"))
