(* Differential oracle: drives the real lib/provider_zai_venice.ml
   against verbatim/host-injected dependency faces (message_stub,
   turn_stub, provider_openai_stub, provider_anthropic_stub, real
   lib/stream.ml). Prints the same lines as the SLA harness. *)
module P = Provider_zai_venice
module M = Message

let out s = print_endline s
let b01 b = if b then "1" else "0"
let opt_s = function Some s -> s | None -> "-"
let opt_b = function Some b -> b01 b | None -> "-"
let opt_i = function Some i -> string_of_int i | None -> "-"
let json_s j = Provider_openai.json_to_string j
let opt_json = function Some j -> json_s j | None -> "-"

let err_s (e : Provider_openai.error) =
  Printf.sprintf "err msg=%s problem=%s status=%s code=%s retry=%s body=%s http=%s cause=%s"
    e.message e.problem (opt_i e.status) (opt_s e.code)
    (opt_i e.retry_after_ms) (opt_s e.body)
    (opt_s e.http) (opt_s e.cause)

let headers_s hs =
  String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) hs)

let native_s = function
  | None -> "-"
  | Some fields ->
      json_s (M.Object fields)

let event_s = function
  | Turn.Step_start r -> Printf.sprintf "step-start index=%d" r.index
  | Turn.Text_start r ->
      Printf.sprintf "text-start id=%s native=%s" r.id (native_s r.native)
  | Turn.Text_delta r ->
      Printf.sprintf "text-delta id=%s text=%s native=%s" r.id
        (json_s (M.String r.text)) (native_s r.native)
  | Turn.Text_end r ->
      Printf.sprintf "text-end id=%s text=%s native=%s" r.id
        (match r.text with Some t -> json_s (M.String t) | None -> "-")
        (native_s r.native)
  | Turn.Reasoning_start r ->
      Printf.sprintf "reasoning-start id=%s native=%s" r.id
        (native_s r.native)
  | Turn.Reasoning_delta r ->
      Printf.sprintf "reasoning-delta id=%s text=%s native=%s" r.id
        (json_s (M.String r.text)) (native_s r.native)
  | Turn.Reasoning_end r ->
      Printf.sprintf "reasoning-end id=%s text=%s native=%s" r.id
        (match r.text with Some t -> json_s (M.String t) | None -> "-")
        (native_s r.native)
  | Turn.Tool_input_start r ->
      Printf.sprintf "tool-input-start id=%s name=%s ns=%s pe=%s native=%s"
        r.id r.name (opt_s r.namespace) (opt_b r.providerExecuted)
        (native_s r.native)
  | Turn.Tool_input_delta r ->
      Printf.sprintf "tool-input-delta id=%s name=%s ns=%s text=%s" r.id
        r.name (opt_s r.namespace) (json_s (M.String r.text))
  | Turn.Tool_input_end r ->
      Printf.sprintf "tool-input-end id=%s name=%s ns=%s native=%s" r.id
        r.name (opt_s r.namespace) (native_s r.native)
  | Turn.Tool_input_error r ->
      Printf.sprintf "tool-input-error id=%s name=%s ns=%s raw=%s" r.id
        r.name (opt_s r.namespace) (json_s (M.String r.raw))
  | Turn.Tool_call r ->
      Printf.sprintf "tool-call id=%s name=%s ns=%s input=%s pe=%s native=%s"
        r.id r.name (opt_s r.namespace) (json_s r.input)
        (opt_b r.providerExecuted) (native_s r.native)
  | Turn.Step_finish r ->
      Printf.sprintf "step-finish index=%d finish=%s usage=%s native=%s"
        r.index r.finish (opt_json r.usage) (native_s r.native)
  | Turn.Finish r ->
      Printf.sprintf "finish finish=%s usage=%s native=%s" r.finish
        (opt_json r.usage) (native_s r.native)
  | Turn.Raw j -> Printf.sprintf "raw %s" (json_s j)

let events_result_s label = function
  | Ok events ->
      out (label ^ " ok " ^ string_of_int (List.length events));
      List.iter (fun e -> out (label ^ " ev " ^ event_s e)) events
  | Error e -> out (label ^ " " ^ err_s e)

let zai_chat_options_s (o : P.zai_chat_options) =
  Printf.sprintf
    "re=%s thinking=%s tool_stream=%s do_sample=%s rf=%s request_id=%s user_id=%s"
    (opt_s o.reasoning_effort)
    (match o.thinking with
     | Some t ->
         Printf.sprintf "(%s,%s)" (opt_s t.type_) (opt_b t.clear_thinking)
     | None -> "-")
    (opt_b o.tool_stream) (opt_b o.do_sample) (opt_s o.response_format)
    (opt_s o.request_id) (opt_s o.user_id)

let () =
  out "== consts";
  List.iter
    (fun (k, v) -> out (k ^ "=" ^ v))
    [
      ("zai_adapter", P.zai_adapter);
      ("zai_messages_adapter", P.zai_messages_adapter);
      ("zai_provider", P.zai_provider);
      ("zai_coding_provider", P.zai_coding_provider);
      ("zai_metadata_key", P.zai_metadata_key);
      ("zai_env", P.zai_env);
      ("zai_base_url", P.zai_base_url);
      ("zai_coding_base_url", P.zai_coding_base_url);
      ("zai_messages_base_url", P.zai_messages_base_url);
      ("zai_responses_base_url", P.zai_responses_base_url);
      ("zai_chat_path", P.zai_chat_path);
      ("zai_messages_path", P.zai_messages_path);
      ("zai_responses_path", P.zai_responses_path);
      ("zai_max_tokens_field", P.zai_max_tokens_field);
      ("zai_reasoning_field", P.zai_reasoning_field);
      ("venice_adapter", P.venice_adapter);
      ("venice_api_name", P.venice_api_name);
      ("venice_provider", P.venice_provider);
      ("venice_metadata_key", P.venice_metadata_key);
      ("venice_env", P.venice_env);
      ("venice_base_url", P.venice_base_url);
      ("venice_path", P.venice_path);
      ("venice_max_tokens_field", P.venice_max_tokens_field);
      ("encrypted_marker", P.encrypted_marker);
    ];
  out ("zai_native_keys=" ^ String.concat "," P.zai_native_keys);
  out
    ("zai_messages_native_keys="
    ^ String.concat "," P.zai_messages_native_keys);
  out ("venice_native_keys=" ^ String.concat "," P.venice_native_keys);
  out ("bearer=" ^ headers_s (P.bearer_headers "sk-123"));
  out ("bearer_empty=" ^ headers_s (P.bearer_headers ""));
  out ("zai_messages_headers=" ^ headers_s (P.zai_messages_headers "k2"))

let () =
  out "== supports_tool_streaming";
  List.iter
    (fun m ->
      out (Printf.sprintf "sts %s %s" (json_s (M.String m))
             (b01 (P.supports_tool_streaming m))))
    [
      "glm-4.6"; "glm-4.5"; "glm-4.10"; "glm-5"; "glm-5.0"; "glm-4";
      "glm-4.6-air"; "glm-4.6x"; "glm-4."; "glm-4.-x"; "glm-";
      "glm-x"; "xglm-9"; "zai/glm-4.6"; "a/b/glm-3.9"; "/glm-4.6";
      "GLM-4.6"; "Glm-4.7-Flash"; "glm-04.06"; "glm-4.6.1";
      "glm-4.6/extra"; "glm-10.2"; "glm-4.60"; "glm-4.59"; "";
      "glm"; "glm-4a"; "org/glm-4.5v"; "org/glm-4.6v";
      "glm-999999999999999999999"; "glm-4.999999999999999999";
    ]

let decode_cases =
  [
    ("none", None);
    ("empty", Some (M.Object []));
    ( "full",
      Some
        (M.Object
           [
             ("reasoningEffort", M.String "high");
             ( "thinking",
               M.Object
                 [ ("type", M.String "enabled"); ("clear_thinking", M.Bool false) ] );
             ("toolStream", M.Bool true);
             ("doSample", M.Bool false);
             ("responseFormat", M.Object [ ("type", M.String "json_object") ]);
             ("requestID", M.String "req-1");
             ("userID", M.String "user-1");
             ("unknown", M.Int 3);
           ]) );
    ("thinking_empty", Some (M.Object [ ("thinking", M.Object []) ]));
    ("thinking_str", Some (M.Object [ ("thinking", M.String "x") ]));
    ( "thinking_bad_clear",
      Some
        (M.Object
           [ ("thinking", M.Object [ ("clear_thinking", M.String "yes") ]) ]) );
    ( "rf_no_type",
      Some (M.Object [ ("responseFormat", M.Object [ ("x", M.Int 1) ]) ]) );
    ("rf_str", Some (M.Object [ ("responseFormat", M.String "json") ]));
    ("bad_re", Some (M.Object [ ("reasoningEffort", M.Int 1) ]));
    ("bad_ts", Some (M.Object [ ("toolStream", M.String "y") ]));
    ("bad_ds", Some (M.Object [ ("doSample", M.Null) ]));
    ("bad_req", Some (M.Object [ ("requestID", M.Bool true) ]));
    ("bad_user", Some (M.Object [ ("userID", M.Array []) ]));
    ( "bad_order",
      Some
        (M.Object
           [ ("userID", M.Int 1); ("reasoningEffort", M.Int 2) ]) );
    ("native_str", Some (M.String "nope"));
    ("native_arr", Some (M.Array [ M.Int 1 ]));
    ("native_null", Some M.Null);
    ( "dup_keys",
      Some
        (M.Object
           [ ("reasoningEffort", M.String "first");
             ("reasoningEffort", M.String "second") ]) );
  ]

let () =
  out "== decode_zai_chat_options";
  List.iter
    (fun (label, native) ->
      match P.decode_zai_chat_options native with
      | Ok o -> out (label ^ " ok " ^ zai_chat_options_s o)
      | Error e -> out (label ^ " " ^ err_s e))
    decode_cases;
  out "== decode_zai_messages_options";
  List.iter
    (fun (label, native) ->
      match P.decode_zai_messages_options native with
      | Ok o ->
          out
            (Printf.sprintf "%s ok effort=%s thinking_type=%s" label
               (opt_s o.effort) (opt_s o.thinking_type))
      | Error e -> out (label ^ " " ^ err_s e))
    [
      ("none", None);
      ("empty", Some (M.Object []));
      ( "full",
        Some
          (M.Object
             [
               ("effort", M.String "max");
               ("thinking", M.Object [ ("type", M.String "enabled") ]);
             ]) );
      ("thinking_str", Some (M.Object [ ("thinking", M.String "x") ]));
      ("bad_effort", Some (M.Object [ ("effort", M.Int 1) ]));
      ( "bad_thinking_type",
        Some (M.Object [ ("thinking", M.Object [ ("type", M.Bool true) ]) ]) );
      ("native_int", Some (M.Int 4));
    ]

let () =
  out "== merge_zai_chat_options";
  let base : P.zai_chat_options =
    {
      reasoning_effort = Some "low";
      thinking = Some { type_ = Some "enabled"; clear_thinking = Some true };
      tool_stream = Some false;
      do_sample = None;
      response_format = Some "text";
      request_id = None;
      user_id = Some "u1";
    }
  in
  let over1 : P.zai_chat_options =
    {
      P.empty_zai_chat_options with
      thinking = Some { type_ = None; clear_thinking = Some false };
      do_sample = Some true;
      request_id = Some "r2";
    }
  in
  out ("merge1 " ^ zai_chat_options_s (P.merge_zai_chat_options base over1));
  out
    ("merge_empty_over "
    ^ zai_chat_options_s
        (P.merge_zai_chat_options base P.empty_zai_chat_options));
  out
    ("merge_empty_base "
    ^ zai_chat_options_s
        (P.merge_zai_chat_options P.empty_zai_chat_options over1));
  let over2 =
    { P.empty_zai_chat_options with reasoning_effort = Some "high" }
  in
  out ("merge2 " ^ zai_chat_options_s (P.merge_zai_chat_options base over2));
  let base_nothink = { base with thinking = None } in
  out
    ("merge_think_new "
    ^ zai_chat_options_s (P.merge_zai_chat_options base_nothink over1));
  out
    ("merge_think_drop "
    ^ zai_chat_options_s
        (P.merge_zai_chat_options base P.empty_zai_chat_options))

let req ?(model = "glm-4.6") ?(tools = []) ?max_tokens base :
    Provider_openai.request =
  { model; tools; max_tokens; base }

let chat_msg role content =
  M.Object [ ("role", M.String role); ("content", M.String content) ]

let () =
  out "== zai_chat_body";
  let base1 =
    M.Object
      [
        ("model", M.String "glm-4.6");
        ("max_completion_tokens", M.Int 100);
        ("store", M.Bool true);
        ("messages", M.Array []);
        ("temperature", M.Float 0.5);
      ]
  in
  let msgs : P.zai_message list =
    [
      P.Chat_message (chat_msg "system" "be terse");
      P.Chat_message (chat_msg "user" "hi \"there\"\n");
      P.Tool_file_result
        {
          id = "call-1";
          name = "read";
          filename = "a.pdf";
          mime = "application/pdf";
          uri = "data:application/pdf;base64,AAA";
        };
    ]
  in
  out
    ("zcb_default "
    ^ json_s (P.zai_chat_body (req ~tools:[ () ] base1) msgs));
  out
    ("zcb_notools "
    ^ json_s (P.zai_chat_body (req base1) msgs));
  out
    ("zcb_oldmodel "
    ^ json_s (P.zai_chat_body (req ~model:"glm-4.5" ~tools:[ () ] base1) msgs));
  let full_opts : P.zai_chat_options =
    {
      reasoning_effort = Some "high";
      thinking = Some { type_ = Some "enabled"; clear_thinking = Some false };
      tool_stream = Some false;
      do_sample = Some true;
      response_format = Some "json_object";
      request_id = Some "req-9";
      user_id = Some "user-9";
    }
  in
  out
    ("zcb_full "
    ^ json_s
        (P.zai_chat_body ~options:full_opts (req ~tools:[ () ] base1) msgs));
  let think_partial =
    {
      P.empty_zai_chat_options with
      thinking = Some { type_ = None; clear_thinking = Some true };
    }
  in
  out
    ("zcb_think_partial "
    ^ json_s (P.zai_chat_body ~options:think_partial (req base1) []));
  let think_empty =
    {
      P.empty_zai_chat_options with
      thinking = Some { type_ = None; clear_thinking = None };
    }
  in
  out
    ("zcb_think_empty "
    ^ json_s (P.zai_chat_body ~options:think_empty (req base1) []));
  let base_no_max =
    M.Object [ ("model", M.String "m"); ("max_tokens", M.Int 7) ]
  in
  out ("zcb_no_max " ^ json_s (P.zai_chat_body (req base_no_max) []));
  let base_dup =
    M.Object
      [
        ("max_completion_tokens", M.Int 1);
        ("max_tokens", M.Int 2);
        ("max_completion_tokens", M.Int 3);
        ("store", M.Bool false);
        ("store", M.Bool true);
        ("reasoning_effort", M.String "old");
      ]
  in
  out
    ("zcb_dup "
    ^ json_s
        (P.zai_chat_body
           ~options:
             { P.empty_zai_chat_options with reasoning_effort = Some "new" }
           (req base_dup) []));
  out ("zcb_nonobj " ^ json_s (P.zai_chat_body (req (M.String "base")) msgs));
  out ("zcb_arrbase " ^ json_s (P.zai_chat_body (req (M.Array [ M.Int 1 ])) []));
  out
    ("lower_tool_file "
    ^ json_s
        (P.lower_zai_message
           (P.Tool_file_result
              {
                id = "i";
                name = "n";
                filename = "f\"x.pdf";
                mime = "m";
                uri = "u";
              })));
  out
    ("thinking_json "
    ^ json_s
        (P.thinking_json { type_ = Some "disabled"; clear_thinking = None }))

let () =
  out "== zai_messages_body";
  let base =
    M.Object
      [
        ("model", M.String "glm-4.6");
        ("max_tokens", M.Int 1024);
        ("messages", M.Array [ chat_msg "user" "hi" ]);
      ]
  in
  let areq : Provider_anthropic.request =
    { thinking = Some "enabled-budget"; base }
  in
  out ("zmb_default " ^ json_s (P.zai_messages_body areq));
  out
    ("zmb_full "
    ^ json_s
        (P.zai_messages_body
           ~options:{ effort = Some "high"; thinking_type = Some "enabled" }
           areq));
  out
    ("zmb_effort_only "
    ^ json_s
        (P.zai_messages_body
           ~options:{ effort = Some "low"; thinking_type = None }
           areq));
  let areq2 : Provider_anthropic.request = { thinking = None; base } in
  out
    ("zmb_think_only "
    ^ json_s
        (P.zai_messages_body
           ~options:{ effort = None; thinking_type = Some "disabled" }
           areq2));
  let base_oc =
    M.Object
      [ ("output_config", M.Object [ ("effort", M.String "old") ]);
        ("thinking", M.Object [ ("type", M.String "old") ]) ]
  in
  out
    ("zmb_replace "
    ^ json_s
        (P.zai_messages_body
           ~options:{ effort = Some "max"; thinking_type = Some "enabled" }
           { thinking = Some "x"; base = base_oc }))

let () =
  out "== venice_url";
  out ("url_default " ^ P.venice_url ());
  out ("url_base " ^ P.venice_url ~base_url:"https://example.test/v1" ());
  out
    ("url_query "
    ^ P.venice_url ~query:[ ("a", "1"); ("b", "x y"); ("a", "2") ] ());
  out ("url_empty_query " ^ P.venice_url ~query:[] ());
  out ("url_trail " ^ P.venice_url ~base_url:"https://h/" ~query:[ ("", "") ] ())

let venice_params_full : P.venice_parameters =
  {
    enable_web_search = Some "auto";
    enable_web_scraping = Some true;
    enable_web_citations = Some false;
    enable_x_search = Some true;
    strip_thinking_response = Some false;
    disable_thinking = Some true;
    include_venice_system_prompt = Some true;
    character_slug = Some "slug-1";
    include_search_results_in_stream = Some true;
    return_search_results_as_documents = Some false;
  }

let () =
  out "== venice_parameters_json";
  out ("vp_empty " ^ json_s (P.venice_parameters_json P.empty_venice_parameters));
  out ("vp_full " ^ json_s (P.venice_parameters_json venice_params_full));
  out
    ("vp_prompt_false "
    ^ json_s
        (P.venice_parameters_json
           {
             P.empty_venice_parameters with
             include_venice_system_prompt = Some false;
           }))

let assistant ?(text = "") ?reasoning ?encrypted_reasoning ?reasoning_details
    ?message_signature ?(tool_calls = []) () : P.venice_message =
  P.Assistant
    {
      text;
      reasoning;
      encrypted_reasoning;
      reasoning_details;
      message_signature;
      tool_calls;
    }

let tool_call id name input : Provider_openai.tool_call =
  { id; name; input; native = None }

let () =
  out "== lower_venice_message";
  let show label (m : P.venice_message) =
    out
      (label ^ " "
      ^ match P.lower_venice_message m with
        | Some j -> json_s j
        | None -> "none")
  in
  show "lvm_chat" (P.Chat_message (chat_msg "user" "hello"));
  show "lvm_empty" (assistant ());
  show "lvm_text" (assistant ~text:"answer" ());
  show "lvm_reasoning" (assistant ~text:"a" ~reasoning:"think" ());
  show "lvm_encrypted"
    (assistant ~text:"a" ~reasoning:"plain" ~encrypted_reasoning:"enc" ());
  show "lvm_details_only"
    (assistant
       ~reasoning_details:
         (M.Array [ M.Object [ ("type", M.String "reasoning.text") ] ])
       ());
  show "lvm_signature" (assistant ~text:"a" ~message_signature:"sig-1" ());
  show "lvm_tool_only"
    (assistant
       ~tool_calls:
         [ (tool_call "c1" "search" (M.Object [ ("q", M.String "x") ]), None) ]
       ());
  show "lvm_tool_sig"
    (assistant ~text:"calling" ~reasoning:"r"
       ~tool_calls:
         [
           ( tool_call "c1" "search"
               (M.Object
                  [
                    ("q", M.String "a\"b\n");
                    ("n", M.Int 3);
                    ("f", M.Float 0.5);
                    ("g", M.Float 2.0);
                    ("arr", M.Array [ M.Bool true; M.Null ]);
                  ]),
             Some "tsig" );
           (tool_call "c2" "noop" (M.Object []), None);
         ]
       ());
  show "lvm_empty_text_reasoning" (assistant ~reasoning:"only" ());
  show "lvm_details_sig"
    (assistant ~text:"a"
       ~reasoning_details:(M.Object [ ("k", M.Float 1e20) ])
       ~message_signature:"s" ())

let () =
  out "== json_to_string_floats";
  List.iter
    (fun f -> out (Printf.sprintf "jf %s" (json_s (M.Float f))))
    [
      0.0; -0.0; 1.0; -1.0; 0.5; 0.1; 1.0 /. 3.0; 123456.0; 1234567.0;
      1e20; 1e21; 1e-5; 0.0001; 0.00001; 2.5e-10; 999999.5; 1000000.5;
      3.14159265358979; 2.0; -2.75; 1e15; 1e16; 4503599627370496.0;
      5e-324; 1.7976931348623157e308; infinity; neg_infinity; nan;
    ];
  List.iter
    (fun s -> out ("js " ^ json_s (M.String s)))
    [
      ""; "plain"; "a\"b\\c"; "line\nfeed\ttab\rret"; "\b\012";
      "\001\031\127"; "utf8 \xc3\xa9 \xe4\xb8\xad";
    ]

let () =
  out "== venice_body";
  let base1 =
    M.Object
      [
        ("model", M.String "venice-model");
        ("store", M.Bool true);
        ("reasoning_effort", M.String "old");
        ("max_completion_tokens", M.Int 50);
        ("messages", M.Array []);
        ("prompt_cache_key", M.String "base-key");
      ]
  in
  let msgs : P.venice_message list =
    [
      P.Chat_message (chat_msg "system" "sys");
      assistant ();
      assistant ~text:"prev" ~reasoning:"r" ();
      P.Chat_message (chat_msg "user" "next");
    ]
  in
  out ("vb_default " ^ json_s (P.venice_body (req base1) msgs));
  out
    ("vb_req_max "
    ^ json_s (P.venice_body (req ~max_tokens:777 base1) msgs));
  let full : P.venice_options =
    {
      reasoning_effort = Some "high";
      reasoning =
        Some { effort = Some "low"; enabled = Some true; summary = Some "auto" };
      parameters = venice_params_full;
      prompt_cache_key = Some "key-1";
      prompt_cache_retention = Some "24h";
      parallel_tool_calls = Some false;
      max_completion_tokens = Some 100;
      max_tokens = Some 200;
      min_p = Some 0.05;
      repetition_penalty = Some 1.1;
      stop_token_ids = Some [ 1; 2; 300 ];
      logprobs = Some true;
      top_logprobs = Some 5;
      max_temp = Some 2.0;
      min_temp = Some 0.0;
      response_format =
        Some (M.Object [ ("type", M.String "json_schema") ]);
      user = Some "user-7";
    }
  in
  out
    ("vb_full "
    ^ json_s
        (P.venice_body ~options:full ~affinity:"aff-1" ~top_k:40
           ~disable_parallel_tool_use:true (req ~max_tokens:777 base1) msgs));
  out
    ("vb_affinity "
    ^ json_s (P.venice_body ~affinity:"aff-2" (req base1) []));
  out
    ("vb_cache_none "
    ^ json_s
        (P.venice_body ~options:full ~affinity:"aff-1" ~cache_none:true
           (req base1) []));
  out
    ("vb_max_tokens_opt "
    ^ json_s
        (P.venice_body
           ~options:{ P.empty_venice_options with max_tokens = Some 200 }
           (req ~max_tokens:777 base1) []));
  out
    ("vb_reasoning_effort_only "
    ^ json_s
        (P.venice_body
           ~options:
             { P.empty_venice_options with reasoning_effort = Some "medium" }
           (req base1) []));
  out
    ("vb_reasoning_only "
    ^ json_s
        (P.venice_body
           ~options:
             {
               P.empty_venice_options with
               reasoning =
                 Some { effort = None; enabled = Some false; summary = None };
             }
           (req base1) []));
  out
    ("vb_parallel_from_disable "
    ^ json_s
        (P.venice_body ~disable_parallel_tool_use:false (req base1) []));
  out
    ("vb_parallel_disable_true "
    ^ json_s
        (P.venice_body ~disable_parallel_tool_use:true (req base1) []));
  out
    ("vb_topk_only "
    ^ json_s (P.venice_body ~top_k:0 (req base1) []));
  out ("vb_nonobj " ^ json_s (P.venice_body (req (M.Int 3)) msgs))

let script ?(events = []) ?(set_reasoning_open = -1) ?(set_finished = -1)
    ?(add_tools = []) () : Provider_openai.step_script =
  {
    is_error = false;
    error = Provider_openai.empty_error;
    events;
    set_reasoning_open;
    set_finished;
    add_tools;
  }

let script_error message problem : Provider_openai.step_script =
  {
    is_error = true;
    error =
      {
        Provider_openai.empty_error with
        message;
        problem;
        body = Some "scripted-body";
      };
    events = [];
    set_reasoning_open = -1;
    set_finished = -1;
    add_tools = [];
  }

let sse_of_payloads payloads =
  String.concat "" (List.map (fun p -> "data: " ^ p ^ "\n\n") payloads)

let run_venice label ?include_raw ~scripts ~finish payloads =
  Provider_openai.step_scripts := scripts;
  Provider_openai.finish_script := finish;
  events_result_s label
    (P.venice_parse_sse ?include_raw (sse_of_payloads payloads))

let ev_text_end ?(id = "text-0") ?text ?native () =
  Turn.Text_end { id; text; native }

let ev_reasoning_end ?(id = "reasoning-0") ?text ?native () =
  Turn.Reasoning_end { id; text; native }

let ev_finish ?(finish = "stop") ?usage ?native () =
  Turn.Finish { finish; usage; native }

let ev_tool_call id ?(name = "search") ?namespace ?(input = M.Object [])
    ?provider_executed ?native () =
  Turn.Tool_call
    { id; name; namespace; input; providerExecuted = provider_executed; native }

let ev_tool_input_end id ?(name = "search") ?namespace ?native () =
  Turn.Tool_input_end { id; name; namespace; native }

let delta_payload delta =
  json_s
    (M.Object
       [
         ( "choices",
           M.Array [ M.Object [ ("delta", delta); ("index", M.Int 0) ] ] );
       ])

let () =
  out "== venice_stream_basic";
  run_venice "vs_basic" ~scripts:[ script (); script () ]
    ~finish:(Ok [ ev_text_end ~text:"hello" (); ev_finish () ])
    [
      delta_payload
        (M.Object [ ("role", M.String "assistant"); ("content", M.String "hel") ]);
      delta_payload (M.Object [ ("content", M.String "lo") ]);
      "[DONE]";
    ];
  run_venice "vs_usage" ~scripts:[ script () ]
    ~finish:(Ok [ ev_text_end (); ev_finish ~finish:"length" () ])
    [
      json_s
        (M.Object
           [
             ( "choices",
               M.Array
                 [
                   M.Object
                     [
                       ("delta", M.Object [ ("content", M.String "x") ]);
                       ("finish_reason", M.String "length");
                     ];
                 ] );
             ( "usage",
               M.Object
                 [
                   ("prompt_tokens", M.Int 10);
                   ("completion_tokens", M.Int 3);
                   ( "prompt_tokens_details",
                     M.Object
                       [ ("cached_tokens", M.Int 4);
                         ("cache_creation_input_tokens", M.Int 6) ] );
                 ] );
           ]);
      "[DONE]";
    ];
  run_venice "vs_usage_has_write" ~scripts:[ script () ]
    ~finish:(Ok [ ev_finish () ])
    [
      {|{"choices":[{"delta":{"content":"x"}}],"usage":{"prompt_tokens_details":{"cache_write_tokens":1,"cache_creation_input_tokens":6}}}|};
      "[DONE]";
    ];
  run_venice "vs_usage_no_details" ~scripts:[ script () ]
    ~finish:(Ok [ ev_finish () ])
    [
      {|{"choices":[{"delta":{}}],"usage":{"prompt_tokens":5}}|};
      "[DONE]";
    ];
  run_venice "vs_no_choices" ~scripts:[ script (); script (); script () ]
    ~finish:(Ok [ ev_finish () ])
    [
      {|{"id":"chatcmpl-1"}|};
      {|{"choices":[]}|};
      {|{"choices":[{"index":0},{"delta":{"content":"second"}}]}|};
      "[DONE]";
    ];
  run_venice "vs_eof_finish" ~scripts:[ script () ]
    ~finish:(Ok [ ev_text_end (); ev_finish () ])
    [ delta_payload (M.Object [ ("content", M.String "tail") ]) ];
  run_venice "vs_finished_flag"
    ~scripts:[ script ~set_finished:1 () ]
    ~finish:(Ok [ ev_finish () ])
    [ delta_payload (M.Object [ ("content", M.String "x") ]) ];
  run_venice "vs_include_raw" ~include_raw:true
    ~scripts:[ script () ]
    ~finish:(Ok [ ev_finish () ])
    [
      delta_payload (M.Object [ ("content", M.String "x") ]);
      "[DONE]";
    ]

let () =
  out "== venice_stream_reasoning";
  run_venice "vs_marker_split"
    ~scripts:[ script (); script (); script () ]
    ~finish:(Ok [ ev_reasoning_end (); ev_text_end (); ev_finish () ])
    [
      delta_payload
        (M.Object [ ("reasoning_content", M.String "abc__ENCRYPT") ]);
      delta_payload
        (M.Object
           [
             ("reasoning_content", M.String "ED_REASONING__secret1");
             ("thought_signature", M.String "msig");
           ]);
      delta_payload
        (M.Object [ ("reasoning_content", M.String "more-secret") ]);
      "[DONE]";
    ];
  run_venice "vs_marker_whole"
    ~scripts:[ script () ]
    ~finish:(Ok [ ev_reasoning_end (); ev_finish () ])
    [
      delta_payload
        (M.Object
           [ ( "reasoning_content",
               M.String "__ENCRYPTED_REASONING__opaque" ) ]);
      "[DONE]";
    ];
  run_venice "vs_marker_open"
    ~scripts:[ script ~set_reasoning_open:1 () ]
    ~finish:(Ok [ ev_reasoning_end (); ev_finish () ])
    [
      delta_payload
        (M.Object
           [ ("reasoning_content", M.String "vis__ENCRYPTED_REASONING__op") ]);
      "[DONE]";
    ];
  run_venice "vs_pending_prefix"
    ~scripts:[ script () ]
    ~finish:(Ok [ ev_reasoning_end ~text:"hello" (); ev_finish () ])
    [
      delta_payload
        (M.Object [ ("reasoning_content", M.String "hello__ENCR") ]);
      "[DONE]";
    ];
  run_venice "vs_pending_underscore"
    ~scripts:[ script (); script () ]
    ~finish:(Ok [ ev_reasoning_end (); ev_finish () ])
    [
      delta_payload (M.Object [ ("reasoning_content", M.String "a_") ]);
      delta_payload (M.Object [ ("reasoning_content", M.String "b_c") ]);
      "[DONE]";
    ];
  run_venice "vs_pending_false_alarm"
    ~scripts:[ script (); script () ]
    ~finish:(Ok [ ev_reasoning_end (); ev_finish () ])
    [
      delta_payload
        (M.Object [ ("reasoning_content", M.String "x__ENCRYPTED_REASONIN") ]);
      delta_payload (M.Object [ ("reasoning_content", M.String "X!") ]);
      "[DONE]";
    ];
  run_venice "vs_details"
    ~scripts:[ script (); script () ]
    ~finish:(Ok [ ev_reasoning_end (); ev_finish () ])
    [
      delta_payload
        (M.Object
           [
             ("reasoning_content", M.String "think ");
             ( "reasoning_details",
               M.Array
                 [
                   M.Object
                     [
                       ("type", M.String "reasoning.text");
                       ("text", M.String "part1 ");
                       ("signature", M.String "dsig1");
                       ("format", M.String "fmt1");
                       ("index", M.Int 0);
                     ];
                   M.Object
                     [
                       ("type", M.String "reasoning.encrypted");
                       ("text", M.String "ignored");
                     ];
                   M.String "junk";
                 ] );
           ]);
      delta_payload
        (M.Object
           [
             ( "reasoning_details",
               M.Array
                 [
                   M.Object
                     [
                       ("type", M.String "reasoning.text");
                       ("text", M.String "part2");
                       ("index", M.Float 2.9);
                     ];
                 ] );
           ]);
      "[DONE]";
    ];
  run_venice "vs_details_encrypted"
    ~scripts:[ script () ]
    ~finish:(Ok [ ev_reasoning_end (); ev_finish () ])
    [
      delta_payload
        (M.Object
           [
             ( "reasoning_content",
               M.String "v__ENCRYPTED_REASONING__enc" );
             ( "reasoning_details",
               M.Array
                 [
                   M.Object
                     [
                       ("type", M.String "reasoning.text");
                       ("text", M.String "detail");
                     ];
                 ] );
           ]);
      "[DONE]";
    ]

let () =
  out "== venice_stream_tools";
  run_venice "vs_tool_sigs"
    ~scripts:
      [
        script
          ~add_tools:[ (0, Some "call-a"); (1, Some "call-b"); (2, None) ]
          ();
        script ();
      ]
    ~finish:
      (Ok
         [
           ev_tool_call "call-a" ();
           ev_tool_input_end "call-b" ();
           ev_tool_call "call-c" ~name:"other" ();
           ev_tool_call "unknown" ();
           ev_text_end ();
           ev_finish ~finish:"tool_calls" ();
         ])
    [
      delta_payload
        (M.Object
           [
             ("thought_signature", M.String "msg-sig");
             ( "tool_calls",
               M.Array
                 [
                   M.Object
                     [
                       ("index", M.Int 0);
                       ("id", M.String "call-a");
                       ("thought_signature", M.String "sig-a");
                     ];
                   M.Object
                     [
                       ("index", M.Int 1);
                       ("thought_signature", M.String "sig-b");
                     ];
                   M.Object
                     [
                       ("index", M.Int 9);
                       ("thought_signature", M.String "sig-unknown");
                     ];
                   M.Object
                     [
                       ("index", M.Int 2);
                       ("thought_signature", M.String "sig-none");
                     ];
                   M.Object [ ("index", M.Int 0) ];
                 ] );
           ]);
      delta_payload
        (M.Object
           [
             ( "tool_calls",
               M.Array
                 [
                   M.Object
                     [
                       ("id", M.String "call-c");
                       ("thought_signature", M.String "sig-c");
                     ];
                   M.Object
                     [
                       ("id", M.String "call-a");
                       ("thought_signature", M.String "sig-a2");
                     ];
                 ] );
           ]);
      "[DONE]";
    ];
  run_venice "vs_native_replace"
    ~scripts:[ script () ]
    ~finish:
      (Ok
         [
           ev_reasoning_end
             ~native:
               [ ("venice", M.Object [ ("old", M.Int 1) ]);
                 ("other", M.String "keep") ]
             ();
           ev_text_end
             ~native:[ ("venice", M.String "old"); ("x", M.Int 2) ] ();
           ev_finish
             ~native:[ ("venice", M.String "old"); ("y", M.Int 3) ] ();
         ])
    [
      json_s
        (M.Object
           [
             ( "choices",
               M.Array
                 [
                   M.Object
                     [
                       ( "delta",
                         M.Object
                           [
                             ("reasoning_content", M.String "r");
                             ( "reasoning_details",
                               M.Array
                                 [
                                   M.Object
                                     [
                                       ("type", M.String "reasoning.text");
                                       ("text", M.String "d");
                                     ];
                                 ] );
                             ("thought_signature", M.String "msig");
                           ] );
                     ];
                 ] );
             ("usage", M.Object [ ("total_tokens", M.Int 9) ]);
           ]);
      "[DONE]";
    ];
  run_venice "vs_passthrough_events"
    ~scripts:
      [
        script
          ~events:
            [
              Turn.Step_start { index = 0 };
              Turn.Text_start { id = "text-0"; native = None };
              Turn.Reasoning_delta
                { id = "reasoning-0"; text = "rd"; native = None };
              Turn.Tool_input_start
                {
                  id = "c1";
                  name = "search";
                  namespace = Some "ns";
                  providerExecuted = Some false;
                  native = None;
                };
              Turn.Tool_input_delta
                { id = "c1"; name = "search"; namespace = None; text = "{" };
              Turn.Tool_input_error
                { id = "c2"; name = "bad"; namespace = None; raw = "junk" };
              Turn.Step_finish
                { index = 0; finish = "stop"; usage = None; native = None };
            ]
          ();
      ]
    ~finish:(Ok [ ev_finish () ])
    [
      delta_payload (M.Object [ ("content", M.String "x") ]);
      "[DONE]";
    ]

let () =
  out "== venice_stream_errors";
  run_venice "vs_error_issues" ~scripts:[] ~finish:(Ok [])
    [
      {|{"error":"bad request","issues":[{"path":["model"],"message":"required"},{"path":["tools",0,"name"],"message":"missing"},{"message":"plain"},{"path":"notarray","message":"p2"},{"path":[true,null],"message":"p3"}]}|};
    ];
  run_venice "vs_error_no_issues" ~scripts:[] ~finish:(Ok [])
    [ {|{"error":"boom"}|} ];
  run_venice "vs_error_issues_notarray" ~scripts:[] ~finish:(Ok [])
    [ {|{"error":"boom","issues":{"x":1}}|} ];
  run_venice "vs_error_object" ~scripts:[ script () ]
    ~finish:(Ok [ ev_finish () ])
    [ {|{"error":{"message":"nested"},"choices":[{"delta":{"content":"x"}}]}|}; "[DONE]" ];
  run_venice "vs_invalid_json" ~scripts:[] ~finish:(Ok []) [ "not json" ];
  run_venice "vs_invalid_json2" ~scripts:[] ~finish:(Ok []) [ {|{"a":}|} ];
  run_venice "vs_step_error"
    ~scripts:[ script_error "shared failed" "unknown" ]
    ~finish:(Ok [])
    [ delta_payload (M.Object [ ("content", M.String "x") ]) ];
  run_venice "vs_finish_error" ~scripts:[ script () ]
    ~finish:
      (Error
         {
           Provider_openai.empty_error with
           message = "OpenAI Chat stream ended without finish_reason";
           problem = "incomplete-stream";
         })
    [
      delta_payload (M.Object [ ("content", M.String "x") ]);
      "[DONE]";
    ];
  run_venice "vs_scalar_json" ~scripts:[ script (); script (); script () ]
    ~finish:(Ok [ ev_finish () ])
    [ "42"; {|"text"|}; "null"; "[DONE]" ];
  run_venice "vs_numbers" ~scripts:[ script () ]
    ~finish:(Ok [ ev_finish () ])
    [
      {|{"choices":[{"delta":{"content":"x","n1":1.50,"n2":1e3,"n3":-0,"n4":123456789012345678901234567890,"n5":0.1}}]}|};
      "[DONE]";
    ];
  run_venice "vs_escapes" ~scripts:[ script () ]
    ~finish:(Ok [ ev_finish () ])
    [
      {|{"choices":[{"delta":{"content":"aAbé\ud83d\ude00\ud800x\udc00","reasoning_content":"r\n\t"}}]}|};
      "[DONE]";
    ]

let () =
  out "== venice_direct_steps";
  Provider_openai.step_scripts := [ script (); script () ];
  Provider_openai.finish_script := Ok [ ev_finish () ];
  let parser = P.create_venice_parser () in
  events_result_s "vds_1"
    (P.venice_step parser
       (delta_payload (M.Object [ ("reasoning_content", M.String "abc__") ])));
  out
    (Printf.sprintf "vds_state pending=%s raw=%s encrypted=%s"
       (json_s (M.String parser.pending))
       (json_s (M.String parser.reasoning_raw))
       (b01 parser.encrypted));
  events_result_s "vds_done" (P.venice_step parser "[DONE]");
  Provider_openai.step_scripts := [];
  Provider_openai.finish_script := Ok [ ev_finish () ];
  let parser2 = P.create_venice_parser ~include_raw:true () in
  events_result_s "vds_raw_error" (P.venice_step parser2 "garbage{");
  events_result_s "vds_raw_done" (P.venice_step parser2 "[DONE]")

let () =
  out "== zai_parse_sse";
  events_result_s "zps_chat"
    (P.zai_chat_parse_sse
       "data: {\"a\":1}\n\ndata: [DONE]\n\ndata: {\"after\":true}\n\n");
  events_result_s "zps_chat_raw"
    (P.zai_chat_parse_sse ~include_raw:true
       ": keepalive\ndata: {\"a\":1}\n\ndata: null\n\ndata: : keepalive\n\n");
  events_result_s "zps_chat_multiline"
    (P.zai_chat_parse_sse "data: {\"a\":\ndata: 1}\n\ndata: [DONE]\n\n");
  events_result_s "zps_msg"
    (P.zai_messages_parse_sse
       "event: message_start\ndata: {\"type\":\"message_start\"}\n\n\
        event: ping\ndata: {\"type\":\"ping\"}\n\n\
        event: other\ndata: {\"x\":1}\n\n\
        data: {\"y\":2}\n\n\
        event: error\ndata: {\"type\":\"error\"}\n\n\
        data: {\"after\":true}\n\n");
  events_result_s "zps_msg_raw"
    (P.zai_messages_parse_sse ~include_raw:true
       "event: other\ndata: {\"x\":1}\n\ndata: [DONE]\n\ndata: {\"y\":2}\n\n");
  events_result_s "zps_empty" (P.zai_chat_parse_sse "");
  events_result_s "zps_no_blank" (P.zai_chat_parse_sse "data: {\"a\":1}\n")
