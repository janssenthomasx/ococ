(* effort_updates differential oracle: drives
   lib/effort_updates.ml through the same case list as
   effort_updates_harness.sla. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" code)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let p label value = Printf.printf "%s=%s\n" label (esc value)
let pb label value = p label (if value then "true" else "false")

let show_msg = function
  | Effort_updates.User t -> "user:" ^ t
  | Effort_updates.Assistant t -> "assistant:" ^ t
  | Effort_updates.Assistant_tool_call { id; name } -> "call:" ^ id ^ ":" ^ name
  | Effort_updates.Tool_result { id; name; result } ->
      "result:" ^ id ^ ":" ^ name ^ ":" ^ Effort_updates.json_to_string result
  | Effort_updates.System t -> "system:" ^ t
  | Effort_updates.Effort { effort; previous } ->
      "effort:"
      ^ (match effort with Some e -> e | None -> "-")
      ^ ":"
      ^ (match previous with Some e -> e | None -> "-")

let show_msgs msgs = String.concat "|" (List.map show_msg msgs)

let req ?provider ?api_name ?updates_override ?thinking ?native_effort ?format
    ?context_management ?reasoning_mode ?body_reasoning_mode ?persistent_reasoning
    ?cache_auto ~model_id ~protocol messages =
  Effort_updates.make_request ?provider ?api_name ?updates_override ?thinking
    ?native_effort ?format ?context_management ?reasoning_mode
    ?body_reasoning_mode ?persistent_reasoning ?cache_auto ~model_id ~protocol
    messages

let anthropic_msgs =
  [
    Effort_updates.System "be brief";
    Effort_updates.User "hello";
    Effort_updates.Assistant_tool_call { id = "t1"; name = "read" };
    Effort_updates.Effort { effort = Some "low"; previous = Some "high" };
    Effort_updates.Tool_result { id = "t1"; name = "read"; result = Message.String "file body" };
    Effort_updates.Assistant "done";
    Effort_updates.User "thanks";
  ]

let () =
  (* claude_version *)
  let cv label id =
    p label
      (match Effort_updates.claude_version id with
       | None -> "none"
       | Some (family, major, minor) -> Printf.sprintf "%s:%d:%d" family major minor)
  in
  cv "cv_opus5" "claude-opus-5";
  cv "cv_opus51" "claude-opus-5.1";
  cv "cv_sonnet45" "claude-sonnet-4-5";
  cv "cv_gateway" "anthropic/claude-opus-5.1-20260101";
  cv "cv_vertex" "claude-opus-4-8@20260101";
  cv "cv_date_minor" "claude-sonnet-5-20260101";
  cv "cv_haiku" "claude-haiku-4.5";
  cv "cv_upper" "CLAUDE-OPUS-5.2";
  cv "cv_notclaude" "gpt-6";
  cv "cv_nodash" "claudeopus-5";
  cv "cv_minor3" "claude-opus-5.123";
  cv "cv_colon" "claude-opus-5:beta";
  (* supports *)
  let sup label r = pb label (Effort_updates.supports r) in
  sup "sup_opus5" (req ~model_id:"claude-opus-5" ~protocol:Effort_updates.Anthropic_messages []);
  sup "sup_opus50_mantle" (req ~model_id:"claude-opus-5.0" ~protocol:Effort_updates.Mantle_messages []);
  sup "sup_opus51_mantle" (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Mantle_messages []);
  sup "sup_sonnet5" (req ~model_id:"claude-sonnet-5" ~protocol:Effort_updates.Anthropic_messages []);
  sup "sup_sonnet51" (req ~model_id:"claude-sonnet-5.1" ~protocol:Effort_updates.Anthropic_messages []);
  sup "sup_opus48" (req ~model_id:"claude-opus-4.8" ~protocol:Effort_updates.Anthropic_messages []);
  sup "sup_thinking_off"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages ~thinking:"disabled" []);
  sup "sup_thinking_between"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages ~thinking:"between_tools" []);
  sup "sup_override_on"
    (req ~model_id:"claude-haiku-4.5" ~protocol:Effort_updates.Anthropic_messages ~updates_override:true []);
  sup "sup_override_off"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages ~updates_override:false []);
  sup "sup_mantle_override"
    (req ~model_id:"claude-opus-5.0" ~protocol:Effort_updates.Mantle_messages ~updates_override:true []);
  sup "sup_gpt6" (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses []);
  sup "sup_gpt55" (req ~model_id:"gpt-5.5" ~protocol:Effort_updates.Openai_responses []);
  sup "sup_gpt6_pro" (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses ~reasoning_mode:"pro" []);
  sup "sup_gpt6_bodypro"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses ~body_reasoning_mode:"pro" []);
  sup "sup_gpt6_ctx"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses
       ~context_management:Message.Null []);
  sup "sup_gpt6_persistent"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses ~persistent_reasoning:true []);
  sup "sup_gpt6_ns" (req ~model_id:"openai/gpt-6.1-mini" ~protocol:Effort_updates.Openai_responses []);
  sup "sup_wrapped_no" (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Wrapped_messages []);
  sup "sup_wrapped_yes"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Wrapped_messages ~updates_override:true []);
  sup "sup_open_resp_no" (req ~model_id:"gpt-6" ~protocol:Effort_updates.Open_responses []);
  sup "sup_other" (req ~model_id:"gemini-3" ~protocol:Effort_updates.Other ~updates_override:true []);
  (* strip / apply / resolve *)
  let with_markers =
    req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages anthropic_msgs
  in
  p "strip1" (show_msgs (Effort_updates.strip_effort_updates with_markers).messages);
  p "strip_none"
    (show_msgs
       (Effort_updates.strip_effort_updates
          (req ~model_id:"x" ~protocol:Effort_updates.Other [ Effort_updates.User "hi" ]))
         .messages);
  p "apply_unsupported"
    (show_msgs
       (Effort_updates.apply_effort_updates
          (req ~model_id:"claude-haiku-4.5" ~protocol:Effort_updates.Anthropic_messages anthropic_msgs))
         .messages);
  p "apply_supported" (show_msgs (Effort_updates.apply_effort_updates with_markers).messages);
  let resolve label r current =
    let resolved, frozen = Effort_updates.resolve_effort_updates r current in
    p label
      (show_msgs resolved.messages ^ "||"
      ^ (match frozen with Some f -> f | None -> "-"))
  in
  resolve "resolve_match"
    (req ~model_id:"x" ~protocol:Effort_updates.Other
       [
         Effort_updates.Effort { effort = Some "low"; previous = Some "high" };
         Effort_updates.User "hi";
         Effort_updates.Effort { effort = Some "medium"; previous = Some "low" };
       ])
    (Some "medium");
  resolve "resolve_mismatch"
    (req ~model_id:"x" ~protocol:Effort_updates.Other
       [ Effort_updates.Effort { effort = Some "low"; previous = Some "high" } ])
    (Some "medium");
  resolve "resolve_none"
    (req ~model_id:"x" ~protocol:Effort_updates.Other [ Effort_updates.User "hi" ])
    (Some "high");
  resolve "resolve_noneffort"
    (req ~model_id:"x" ~protocol:Effort_updates.Other
       [ Effort_updates.Effort { effort = None; previous = Some "high" } ])
    None;
  (* normalize *)
  p "normalize1" (show_msgs (Effort_updates.normalize_tool_history anthropic_msgs));
  p "normalize2"
    (show_msgs
       (Effort_updates.normalize_tool_history
          [
            Effort_updates.Assistant_tool_call { id = "a"; name = "x" };
            Effort_updates.Assistant_tool_call { id = "b"; name = "y" };
            Effort_updates.System "held";
            Effort_updates.Tool_result { id = "a"; name = "x"; result = Message.Int 1 };
            Effort_updates.System "still held";
            Effort_updates.Tool_result { id = "b"; name = "y"; result = Message.Int 2 };
            Effort_updates.User "after";
          ]));
  p "normalize3"
    (show_msgs
       (Effort_updates.normalize_tool_history
          [
            Effort_updates.Assistant_tool_call { id = "a"; name = "x" };
            Effort_updates.Effort { effort = Some "low"; previous = None };
          ]));
  p "normalize4"
    (show_msgs
       (Effort_updates.normalize_tool_history
          [ Effort_updates.System "free"; Effort_updates.User "hi" ]));
  (* json_to_string *)
  p "json1"
    (Effort_updates.json_to_string
       (Message.Object
          [
            ("a", Message.Int 3); ("b", Message.Float 1.5); ("c", Message.String "x\"y\n");
            ("d", Message.Array [ Message.Bool true; Message.Null ]);
          ]));
  p "json2" (Effort_updates.json_to_string (Message.Float 0.0000123));
  p "json3" (Effort_updates.json_to_string (Message.String "caf\xc3\xa9 \x01"));
  p "json4" (Effort_updates.json_to_string (Message.Float 1000000.0));
  (* anthropic compile *)
  let anth label r =
    let messages, oc = Effort_updates.compile_anthropic r in
    p label
      (Effort_updates.json_to_string messages ^ "||"
      ^ (match oc with None -> "-" | Some j -> Effort_updates.json_to_string j))
  in
  anth "anth1"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages
       ~native_effort:"high" anthropic_msgs);
  anth "anth_cache"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages
       ~native_effort:"high" ~cache_auto:true anthropic_msgs);
  anth "anth_cache_marker_tail"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages
       ~cache_auto:true
       [ Effort_updates.User "q"; Effort_updates.Effort { effort = Some "low"; previous = None } ]);
  anth "anth_nohold"
    (req ~model_id:"claude-sonnet-4.5" ~protocol:Effort_updates.Anthropic_messages
       ~updates_override:true anthropic_msgs);
  anth "anth_format"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages
       ~format:(Message.Object [ ("type", Message.String "json_schema") ])
       [ Effort_updates.User "hi" ]);
  anth "anth_toolmerge"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages
       [
         Effort_updates.Assistant_tool_call { id = "a"; name = "x" };
         Effort_updates.Assistant_tool_call { id = "b"; name = "y" };
         Effort_updates.Tool_result { id = "a"; name = "x"; result = Message.Object [ ("k", Message.Int 1) ] };
         Effort_updates.Tool_result { id = "b"; name = "y"; result = Message.String "ok" };
       ]);
  anth "anth_system_first"
    (req ~model_id:"claude-opus-4.8" ~protocol:Effort_updates.Anthropic_messages
       ~updates_override:true
       [ Effort_updates.System "sys"; Effort_updates.User "hi" ]);
  anth "anth_system_nohold_first"
    (req ~model_id:"claude-sonnet-4.5" ~protocol:Effort_updates.Anthropic_messages
       ~updates_override:true
       [ Effort_updates.System "sys"; Effort_updates.User "hi" ]);
  anth "anth_unsupported_strip"
    (req ~model_id:"claude-haiku-4.5" ~protocol:Effort_updates.Anthropic_messages anthropic_msgs);
  anth "anth_effort_none"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages
       [ Effort_updates.Effort { effort = None; previous = Some "high" }; Effort_updates.User "hi" ]);
  (* betas *)
  let betas label r existing =
    let messages, _ = Effort_updates.compile_anthropic r in
    p label (String.concat "," (Effort_updates.anthropic_betas messages existing))
  in
  betas "betas_marker"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages anthropic_msgs)
    None;
  betas "betas_existing"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages [ Effort_updates.User "hi" ])
    (Some "foo, interleaved-thinking-2025-05-14 , bar");
  betas "betas_dup"
    (req ~model_id:"claude-opus-5.1" ~protocol:Effort_updates.Anthropic_messages anthropic_msgs)
    (Some "mid-conversation-output-config-2026-07-01");
  (* responses compile *)
  let resp label r =
    let input, reasoning = Effort_updates.compile_responses r in
    p label
      (Effort_updates.json_to_string input ^ "||"
      ^ (match reasoning with None -> "-" | Some j -> Effort_updates.json_to_string j))
  in
  let resp_msgs =
    [
      Effort_updates.System "be brief";
      Effort_updates.User "hello";
      Effort_updates.Effort { effort = Some "low"; previous = Some "medium" };
      Effort_updates.Effort { effort = Some "high"; previous = Some "low" };
      Effort_updates.Assistant_tool_call { id = "t1"; name = "read" };
      Effort_updates.Tool_result { id = "t1"; name = "read"; result = Message.Array [ Message.Int 1 ] };
      Effort_updates.Assistant "done";
    ]
  in
  resp "resp1"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses ~native_effort:"medium" resp_msgs);
  resp "resp_mode"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses ~reasoning_mode:"standard"
       [ Effort_updates.User "hi" ]);
  resp "resp_unsupported"
    (req ~model_id:"gpt-5.5" ~protocol:Effort_updates.Openai_responses resp_msgs);
  resp "resp_effort_none"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses
       [ Effort_updates.Effort { effort = None; previous = None } ]);
  let trigger label r =
    let input, reasoning = Effort_updates.compact_trigger_input r in
    p label
      (Effort_updates.json_to_string input ^ "||"
      ^ (match reasoning with None -> "-" | Some j -> Effort_updates.json_to_string j))
  in
  trigger "trigger1"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses resp_msgs);
  let endpoint label r =
    let input, reasoning = Effort_updates.compact_endpoint_input r in
    p label
      (Effort_updates.json_to_string input ^ "||"
      ^ (match reasoning with None -> "-" | Some j -> Effort_updates.json_to_string j))
  in
  endpoint "endpoint1"
    (req ~model_id:"gpt-6" ~protocol:Effort_updates.Openai_responses resp_msgs);
  (* wrapped *)
  p "wrapped_apis"
    (String.concat "," (List.map (fun (a, b) -> a ^ ":" ^ b) Effort_updates.wrapped_apis));
  p "wrapped_proto_msg"
    (match Effort_updates.wrapped_protocol "messages" with
     | Effort_updates.Wrapped_messages -> "wrapped"
     | _ -> "other");
  p "wrapped_proto_resp"
    (match Effort_updates.wrapped_protocol "responses" with
     | Effort_updates.Open_responses -> "open"
     | _ -> "other");
  pb "native_sys_opus48"
    (Effort_updates.supports_native_system_updates
       (req ~model_id:"claude-opus-4.8" ~protocol:Effort_updates.Anthropic_messages []));
  pb "native_sys_opus47"
    (Effort_updates.supports_native_system_updates
       (req ~model_id:"claude-opus-4.7" ~protocol:Effort_updates.Anthropic_messages []));
  pb "native_sys_sonnet5"
    (Effort_updates.supports_native_system_updates
       (req ~model_id:"claude-sonnet-5" ~protocol:Effort_updates.Anthropic_messages []))
