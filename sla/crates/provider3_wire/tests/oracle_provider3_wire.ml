(* Oracle for provider3_wire: compiles the real lib/provider3_wire.ml
   with real json/tool_schema_projection/effort_updates and stub
   Message/Provider_openai/Models_catalog/Ai_freeform modules
   carrying only the used surface. failwith sites print as
   RAISED <message>. *)

module PW = Provider3_wire
module M = Message

let line s =
  print_string s;
  print_char '\n'

let case label = line ("== " ^ label)

let esc s = Printf.sprintf "%S" s

let rec show_msg = function
  | M.Null -> "null"
  | M.Bool b -> if b then "true" else "false"
  | M.Int i -> string_of_int i
  | M.Float f -> Printf.sprintf "%g" f
  | M.String s -> esc s
  | M.Array items -> "[" ^ String.concat "," (List.map show_msg items) ^ "]"
  | M.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ show_msg v) fields)
      ^ "}"

let show_json j = Json.to_string j

let show_opt_str = function None -> "none" | Some s -> "some:" ^ s

let show_opt_bool = function
  | None -> "none"
  | Some b -> "some:" ^ if b then "true" else "false"

let show_freeform = function
  | None -> "-"
  | Some (Ai_freeform.Text f) -> "text:" ^ show_opt_str f
  | Some (Ai_freeform.Lark { grammar; field }) ->
      "lark:" ^ grammar ^ ":" ^ show_opt_str field
  | Some (Ai_freeform.Regex { pattern; field }) ->
      "regex:" ^ pattern ^ ":" ^ show_opt_str field

let show_tool (t : Provider_openai.tool) =
  t.name ^ "|" ^ t.description ^ "|" ^ show_msg t.input_schema ^ "|"
  ^ show_opt_bool t.async_ ^ "|"
  ^ (match t.native with None -> "-" | Some n -> show_msg n)
  ^ "|" ^ show_freeform t.freeform

let show_tools tools =
  "[" ^ String.concat ";" (List.map show_tool tools) ^ "]"

let show_msg_list items =
  "[" ^ String.concat ";" (List.map show_msg items) ^ "]"

let raised f =
  try f () with Failure msg -> line ("RAISED " ^ msg)

let msg_of_text s = PW.message_of_json (Json.parse_exn s)

let tool name schema =
  Provider_openai.make_tool ~name ~description:("desc-" ^ name)
    ~input_schema:(msg_of_text schema) ()

let cases_j () =
  case "j01";
  line (show_json (PW.json_of_message M.Null));
  case "j02";
  line (show_json (PW.json_of_message (M.Bool true)));
  case "j03";
  line (show_json (PW.json_of_message (M.Int (-42))));
  case "j04";
  line (show_json (PW.json_of_message (M.Float 1.5)));
  case "j05";
  line (show_json (PW.json_of_message (M.Float 1e20)));
  case "j06";
  line (show_json (PW.json_of_message (M.Float (-0.0))));
  case "j07";
  line (show_json (PW.json_of_message (M.String "a\"b\\c\nd")));
  case "j08";
  line
    (show_json
       (PW.json_of_message
          (M.Object
             [
               ("a", M.Array [ M.Int 1; M.Float 2.5; M.Null ]);
               ("b", M.Object [ ("c", M.Bool false) ]);
             ])));
  let num label s =
    case label;
    line (show_msg (PW.message_of_json (Json.Number s)))
  in
  num "j09" "42";
  num "j10" "-7";
  num "j11" "0x10";
  num "j12" "1e3";
  num "j13" "1.5";
  num "j14" "abc";
  num "j15" "1_000";
  num "j16" "9223372036854775807";
  num "j17" "0b101";
  num "j18" "3.141592653589793";
  num "j19" "-0";
  num "j20" "1e999";
  case "j21";
  line (show_msg (msg_of_text "{\"a\":[1,2.5,\"x\",null,true],\"b\":{}}"));
  case "j22";
  line (show_json (PW.json_of_message (msg_of_text "{\"a\":[1,2.5]}")))

let cases_d () =
  case "d01";
  line (show_tools (PW.dedupe_tools []));
  case "d02";
  line
    (show_tools
       (PW.dedupe_tools [ tool "a" "{}"; tool "b" "{}"; tool "a" "{\"x\":1}" ]));
  case "d03";
  line
    (show_tools
       (PW.dedupe_tools
          [
            tool "a" "{\"n\":1}";
            tool "a" "{\"n\":2}";
            tool "a" "{\"n\":3}";
          ]));
  case "d04";
  line
    (show_tools
       (PW.dedupe_tools
          [
            Provider_openai.make_tool ~name:"t" ~description:"d"
              ~input_schema:M.Null ~async_:true
              ~native:(M.Object [ ("openai", M.Object [ ("type", M.String "web_search") ]) ])
              ~freeform:(Ai_freeform.Lark { grammar = "g"; field = Some "f" })
              ();
          ]))

let cases_s () =
  let san label settings =
    case label;
    line (show_opt_str (PW.sanitizer_of_settings settings))
  in
  san "s01" None;
  san "s02" (Some (Json.parse_exn "{\"sanitizer\":\"gemini\"}"));
  san "s03"
    (Some
       (Json.parse_exn
          "{\"sanitizer\":\"moonshot\",\"compatibility\":{\"sanitizer\":\"gemini\"}}"));
  san "s04"
    (Some (Json.parse_exn "{\"compatibility\":{\"sanitizer\":5},\"sanitizer\":\"none\"}"));
  san "s05" (Some (Json.parse_exn "{\"compatibility\":\"x\"}"));
  san "s06" (Some (Json.parse_exn "[]"));
  san "s07" (Some (Json.parse_exn "{\"compatibility\":{}}"))

let proj label ?sanitizer ?protocol_sanitizer model_id schema =
  case label;
  line
    (show_tools
       (PW.project_tools ?sanitizer ?protocol_sanitizer ~model_id
          [ tool "t" schema ]))

let cases_p () =
  proj "p01" "gpt-5" "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"}}}";
  proj "p02" "gpt-5" "{\"properties\":{\"a\":{}}}";
  proj "p03" "gpt-5" "{\"type\":\"string\"}";
  proj "p04" "gpt-5" "{\"not\":{\"type\":\"null\"},\"properties\":{}}";
  proj "p05" "gpt-5" "{\"anyOf\":[{\"type\":\"object\"},{\"type\":\"null\"}]}";
  proj "p06" "gpt-5" "{\"anyOf\":[{\"type\":\"object\",\"x\":1}]}";
  proj "p07" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"},\"b\":{\"type\":\"number\"}},\"required\":[\"a\",\"c\",5]}";
  proj "p08" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\",\"minimum\":5,\"exclusiveMinimum\":true}}}";
  proj "p09" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"number\",\"maximum\":9,\"exclusiveMaximum\":false}}}";
  proj "p10" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"},{\"type\":\"number\"}],\"additionalItems\":{\"type\":\"boolean\"}}}}";
  proj "p11" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":{\"type\":\"string\"},\"additionalItems\":{\"type\":\"boolean\"}}}}";
  proj "p12" "gemini-2.5-pro"
    "{\"type\":\"object\",\"$defs\":{\"node\":{\"type\":\"object\",\"properties\":{\"next\":{\"$ref\":\"#/$defs/node\"},\"val\":{\"type\":\"string\"}},\"required\":[\"val\"]}},\"properties\":{\"root\":{\"$ref\":\"#/$defs/node\"}}}";
  proj "p13" "gemini-2.5-pro"
    "{\"type\":\"object\",\"$defs\":{\"node\":{\"type\":\"object\",\"properties\":{\"next\":{\"$ref\":\"#/$defs/node\"}},\"required\":[\"next\"]}},\"properties\":{\"root\":{\"$ref\":\"#/$defs/node\"}}}";
  proj "p14" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"object\",\"properties\":{\"b\":{\"$ref\":\"#\"}},\"required\":[\"b\"]}}}";
  proj "p15" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":{\"$ref\":\"#\"},\"minItems\":1}}}";
  proj "p16" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":{\"$ref\":\"#\"},\"minItems\":0}}}";
  proj "p17" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"const\":{\"$ref\":\"#\"},\"default\":[1,{\"x\":2}]}}}";
  proj "p18" "kimi-k2" "{\"type\":\"object\",\"properties\":{\"a\":{\"enum\":[\"x\",\"y\"]}}}";
  proj "p19" "kimi-k2" "{\"type\":\"object\",\"properties\":{\"a\":{\"enum\":[1,null]}}}";
  proj "p20" "kimi-k2" "{\"type\":\"object\",\"properties\":{\"a\":{\"enum\":[1,\"x\",true]}}}";
  proj "p21" "kimi-k2" "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\",\"enum\":[\"x\"]}}}";
  proj "p22" "kimi-k2" "{\"type\":\"object\",\"properties\":{\"a\":{\"$ref\":\"#/$defs/x\",\"type\":\"object\"}}}";
  proj "p23" "kimi-k2"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}}}";
  proj "p24" "kimi-k2"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"},{\"type\":\"number\"}]}}}";
  proj "p25" "kimi-k2"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"prefixItems\":[{\"type\":\"string\"}],\"items\":{\"type\":\"number\"},\"unevaluatedItems\":false}}}";
  proj "p26" "kimi-k2"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"prefixItems\":5}}}";
  proj "p27" "kimi-k2"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"prefixItems\":5,\"items\":{\"type\":\"string\"}}}}";
  proj "p28" ~sanitizer:"none" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}}}";
  proj "p29" ~sanitizer:"gemini" "gpt-5"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}}}";
  proj "p30" ~sanitizer:"bogus" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}}}";
  proj "p31" ~protocol_sanitizer:"moonshot" "gemini-2.5-pro"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"enum\":[\"x\"]}}}";
  proj "p32" ~sanitizer:"gemini" ~protocol_sanitizer:"moonshot" "gpt-5"
    "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}}}";
  proj "p33" "GEMINI-x" "{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}}}";
  proj "p34" "gpt-5" "\"notanobject\"";
  proj "p35" "gemini-2.5-pro" "5"

let cases_a () =
  let app label route body hosted =
    case label;
    line (show_msg (PW.append_hosted route (msg_of_text body) (List.map msg_of_text hosted)))
  in
  app "a01" PW.Tools_array "{\"tools\":[{\"type\":\"function\"}],\"x\":1}"
    [ "{\"type\":\"web_search\"}" ];
  app "a02" PW.Tools_array "{\"x\":1}" [ "{\"type\":\"web_search\"}" ];
  app "a03" PW.Tools_array "{\"tools\":\"nope\"}" [ "{\"type\":\"web_search\"}" ];
  app "a04" PW.Tools_array "{\"tools\":[1]}" [];
  app "a05" PW.Tools_array "[1,2]" [ "{\"type\":\"web_search\"}" ];
  app "a06" PW.Gemini_tools "{\"tools\":[{\"functionDeclarations\":[]}]}"
    [ "{\"googleSearch\":{}}" ];
  app "a07" PW.Bedrock_tool_config
    "{\"toolConfig\":{\"tools\":[{\"toolSpec\":{}}],\"toolChoice\":{}},\"x\":1}"
    [ "{\"systemTool\":{}}" ];
  app "a08" PW.Bedrock_tool_config "{\"x\":1}" [ "{\"systemTool\":{}}" ];
  app "a09" PW.Bedrock_tool_config "{\"toolConfig\":{\"tools\":5}}"
    [ "{\"systemTool\":{}}" ];
  app "a10" PW.Bedrock_tool_config "{\"toolConfig\":5}" [ "{\"systemTool\":{}}" ]

let ref id provider variant : M.model_ref = { id; providerID = provider; variant }

let base : M.base = { id = "m1"; metadata = None; time_created = 0L }

let sel model previous = M.ModelSelected { base; model; previous }

let show_marker (e, p) = show_opt_str e ^ "/" ^ show_opt_str p

let cases_e () =
  let marker label message model =
    case label;
    line
      (match PW.effort_marker message model with
       | None -> "none"
       | Some m -> show_marker m)
  in
  let cur = ref "gpt-6" "openai" None in
  marker "e01" (M.Other "x") cur;
  marker "e02" (sel (ref "gpt-6" "openai" (Some "high")) None) cur;
  marker "e03"
    (sel (ref "gpt-6" "openai" (Some "high")) (Some (ref "gpt-6" "openai" (Some "low"))))
    cur;
  marker "e04"
    (sel (ref "gpt-5" "openai" (Some "high")) (Some (ref "gpt-6" "openai" (Some "low"))))
    cur;
  marker "e05"
    (sel (ref "gpt-6" "openai" (Some "high")) (Some (ref "gpt-6" "azure" (Some "low"))))
    cur;
  marker "e06"
    (sel (ref "gpt-6" "openai" None) (Some (ref "gpt-6" "openai" (Some "default"))))
    cur;
  marker "e07"
    (sel
       (ref "gpt-6" "openai" (Some "persistent"))
       (Some (ref "gpt-6" "openai" (Some "max"))))
    cur;
  marker "e08"
    (sel
       (ref "claude-x" "anthropic" (Some "persistent"))
       (Some (ref "claude-x" "anthropic" (Some "low"))))
    (ref "claude-x" "anthropic" None);
  marker "e09"
    (sel (ref "gpt-6" "openai" (Some "turbo")) (Some (ref "gpt-6" "openai" (Some "low"))))
    cur;
  marker "e10"
    (sel (ref "gpt-6" "openai" (Some "low")) (Some (ref "gpt-6" "openai" (Some "turbo"))))
    cur;
  case "e11";
  line
    ("["
    ^ String.concat ";"
        (List.map show_marker
           (PW.effort_markers
              [
                M.Other "a";
                sel (ref "gpt-6" "openai" (Some "low")) (Some (ref "gpt-6" "openai" None));
                sel (ref "gpt-6" "openai" (Some "high")) (Some (ref "gpt-6" "openai" (Some "low")));
              ]
              cur))
    ^ "]");
  let plan label ~protocol ~model_id ?updates_override ?thinking
      ?context_management ?reasoning_mode ?body_reasoning_mode
      ?persistent_reasoning ~current history model =
    case label;
    let keep, frozen =
      PW.effort_plan ~protocol ~model_id ?updates_override ?thinking
        ?context_management ?reasoning_mode ?body_reasoning_mode
        ?persistent_reasoning ~current history model
    in
    line ((if keep then "keep" else "strip") ^ " " ^ show_opt_str frozen)
  in
  let hist2 =
    [
      sel (ref "m" "p" (Some "low")) (Some (ref "m" "p" None));
      sel (ref "m" "p" (Some "high")) (Some (ref "m" "p" (Some "low")));
    ]
  in
  let mref = ref "m" "p" None in
  plan "e12" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-opus-5"
    ~current:(Some "high") hist2 mref;
  plan "e13" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-opus-5"
    ~current:(Some "low") hist2 mref;
  plan "e14" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-opus-4-5"
    ~current:(Some "high") hist2 mref;
  plan "e15" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-sonnet-5-1"
    ~current:(Some "high") hist2 mref;
  plan "e16" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-sonnet-5-0"
    ~current:(Some "high") hist2 mref;
  plan "e17" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-opus-5"
    ~thinking:"disabled" ~current:(Some "high") hist2 mref;
  plan "e18" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-opus-4"
    ~updates_override:true ~current:(Some "high") hist2 mref;
  plan "e19" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-opus-5"
    ~updates_override:false ~current:(Some "high") hist2 mref;
  plan "e20" ~protocol:Effort_updates.Mantle_messages ~model_id:"claude-opus-5"
    ~current:(Some "high") hist2 mref;
  plan "e21" ~protocol:Effort_updates.Mantle_messages ~model_id:"claude-opus-5-1"
    ~current:(Some "high") hist2 mref;
  plan "e22" ~protocol:Effort_updates.Mantle_messages ~model_id:"claude-opus-5"
    ~updates_override:true ~current:(Some "high") hist2 mref;
  plan "e23" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-6"
    ~current:(Some "high") hist2 mref;
  plan "e24" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-5.2"
    ~current:(Some "high") hist2 mref;
  plan "e25" ~protocol:Effort_updates.Openai_responses ~model_id:"openai/gpt-7-mini"
    ~current:(Some "high") hist2 mref;
  plan "e26" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-6"
    ~reasoning_mode:"pro" ~current:(Some "high") hist2 mref;
  plan "e27" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-6"
    ~body_reasoning_mode:"pro" ~current:(Some "high") hist2 mref;
  plan "e28" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-6"
    ~context_management:(M.Object []) ~current:(Some "high") hist2 mref;
  plan "e29" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-6"
    ~persistent_reasoning:true ~current:(Some "high") hist2 mref;
  plan "e30" ~protocol:Effort_updates.Wrapped_messages ~model_id:"claude-opus-5"
    ~current:(Some "high") hist2 mref;
  plan "e31" ~protocol:Effort_updates.Wrapped_messages ~model_id:"claude-opus-5"
    ~updates_override:true ~current:(Some "high") hist2 mref;
  plan "e32" ~protocol:Effort_updates.Open_responses ~model_id:"gpt-6"
    ~updates_override:false ~current:(Some "high") hist2 mref;
  plan "e33" ~protocol:Effort_updates.Other ~model_id:"gpt-6"
    ~updates_override:true ~current:(Some "high") hist2 mref;
  plan "e34" ~protocol:Effort_updates.Anthropic_messages ~model_id:"claude-opus-5"
    ~current:None [] mref;
  plan "e35" ~protocol:Effort_updates.Anthropic_messages
    ~model_id:"anthropic.claude-opus-5-20260101" ~current:(Some "high") hist2 mref;
  plan "e36" ~protocol:Effort_updates.Anthropic_messages
    ~model_id:"claude-haiku-6" ~current:(Some "high") hist2 mref;
  plan "e37" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-6x"
    ~current:(Some "high") hist2 mref;
  plan "e38" ~protocol:Effort_updates.Openai_responses ~model_id:"gpt-6.5"
    ~current:(Some "high") hist2 mref

let cases_n () =
  let nat label settings overlay =
    case label;
    let r = PW.responses_native settings overlay in
    line
      ("cm=["
      ^ String.concat ","
          (List.map
             (function None -> "none" | Some i -> string_of_int i)
             r.context_management)
      ^ "] mode=" ^ show_opt_str r.reasoning_mode ^ " ctx="
      ^ show_opt_str r.reasoning_context ^ " deadline="
      ^ show_opt_str r.persistent_deadline ^ " requested="
      ^ if r.persistent_requested then "true" else "false")
  in
  nat "n01" None None;
  nat "n02"
    (Some
       (Json.parse_exn
          "{\"reasoningMode\":\"pro\",\"reasoningContext\":\"all\",\"contextManagement\":[{\"compactThreshold\":100},{\"compactThreshold\":2.5},{}]}"))
    None;
  nat "n03"
    (Some (Json.parse_exn "{\"reasoningMode\":\"pro\"}"))
    (Some (Json.parse_exn "{\"reasoningMode\":\"standard\"}"));
  nat "n04" None
    (Some
       (Json.parse_exn
          "{\"experimental\":{\"persistentReasoning\":{\"deadline\":\"2026-01-01\"}}}"));
  nat "n05"
    (Some
       (Json.parse_exn
          "{\"experimental\":{\"persistentReasoning\":{\"deadline\":\"s\"}}}"))
    (Some (Json.parse_exn "{\"experimental\":{}}"));
  nat "n06" None (Some (Json.parse_exn "{\"contextManagement\":\"x\"}"));
  nat "n07" None
    (Some
       (Json.parse_exn
          "{\"contextManagement\":[{\"compactThreshold\":\"9\"},5,null]}"));
  nat "n08" None (Some (Json.parse_exn "{\"experimental\":{\"persistentReasoning\":5}}"));
  let brm label overlay =
    case label;
    line (show_opt_str (PW.body_reasoning_mode overlay))
  in
  brm "n09" None;
  brm "n10" (Some (Json.parse_exn "{\"reasoning\":{\"mode\":\"pro\"}}"));
  brm "n11" (Some (Json.parse_exn "{\"reasoning\":{\"mode\":5}}"));
  brm "n12" (Some (Json.parse_exn "{\"reasoning\":\"x\"}"))

let cases_h () =
  let decl label settings overlay =
    case label;
    line (show_msg_list (PW.hosted_declarations settings overlay))
  in
  decl "h01" None None;
  decl "h02"
    (Some (Json.parse_exn "{\"hostedTools\":[{\"type\":\"web_search\"},5]}"))
    None;
  decl "h03"
    (Some
       (Json.parse_exn
          "{\"tools\":[{\"type\":\"function\",\"name\":\"f\"},{\"type\":\"web_search\"},{\"name\":\"x\"},7]}"))
    None;
  decl "h04"
    (Some (Json.parse_exn "{\"hostedTools\":[{\"type\":\"from_settings\"}]}"))
    (Some (Json.parse_exn "{\"hostedTools\":[{\"type\":\"from_overlay\"}]}"));
  decl "h05"
    (Some (Json.parse_exn "{\"tools\":[{\"type\":\"web_search\"}]}"))
    (Some (Json.parse_exn "{\"tools\":[{\"type\":\"function\"}]}"));
  decl "h06" None (Some (Json.parse_exn "{\"hostedTools\":\"x\",\"tools\":[{\"type\":\"web_search\"}]}"));
  let strip label overlay =
    case label;
    line
      (match PW.strip_hosted_overlay overlay with
       | None -> "none"
       | Some j -> show_json j)
  in
  strip "h07" None;
  strip "h08"
    (Some
       (Json.parse_exn
          "{\"hostedTools\":[1],\"tools\":[{\"type\":\"function\",\"name\":\"f\"},{\"type\":\"web_search\"},9,{\"name\":\"x\"}],\"keep\":1}"));
  strip "h09" (Some (Json.parse_exn "{\"tools\":\"x\",\"hostedTools\":[]}"));
  strip "h10" (Some (Json.parse_exn "[1]"));
  strip "h11" (Some (Json.parse_exn "{\"tools\":[{\"type\":\"function\"},{\"type\":\"function\"}]}"))

let cases_o () =
  let of_tools label key proto tools =
    case label;
    raised (fun () -> line (show_msg_list (PW.hosted_of_tools ~key ~protocol_name:proto tools)))
  in
  let native_tool name native =
    Provider_openai.make_tool ~name ~description:"d" ~input_schema:M.Null
      ~native ()
  in
  of_tools "o01" "openai" "OpenAI Responses" [ tool "plain" "{}" ];
  of_tools "o02" "openai" "OpenAI Responses"
    [
      native_tool "ws"
        (M.Object [ ("openai", M.Object [ ("type", M.String "web_search") ]) ]);
    ];
  of_tools "o03" "openai" "OpenAI Responses"
    [
      native_tool "ws"
        (M.Object [ ("alibaba", M.Object [ ("type", M.String "web_search") ]) ]);
    ];
  of_tools "o04" "openai" "OpenAI Responses" [ native_tool "ws" (M.String "x") ];
  of_tools "o05" "openai" "OpenAI Responses"
    [ native_tool "ws" (M.Object [ ("openai", M.String "x") ]) ];
  of_tools "o06" "alibaba" "Alibaba Responses"
    [
      tool "plain" "{}";
      native_tool "ci"
        (M.Object
           [
             ("alibaba", M.Object [ ("type", M.String "code_interpreter") ]);
             ("openai", M.Object [ ("type", M.String "code_interpreter") ]);
           ]);
    ]

let cases_v () =
  let validate label kind hosted =
    case label;
    raised (fun () ->
        line
          (show_msg_list
             (PW.validate_hosted ~kind ~model_id:"gpt-6" (List.map msg_of_text hosted))))
  in
  validate "v01" PW.Hosted_cohere [ "{\"type\":\"web_search\"}" ];
  validate "v02" PW.Hosted_chat [ "{\"name\":\"ws\",\"type\":\"web_search\"}" ];
  validate "v03" PW.Hosted_chat [ "{\"type\":\"web_search\"}" ];
  validate "v04" PW.Hosted_chat [ "{}" ];
  validate "v05" PW.Hosted_mistral [ "{\"name\":\"ws\"}" ];
  validate "v06" PW.Hosted_responses [ "{\"type\":\"web_search\"}" ];
  validate "v07" PW.Hosted_responses [ "{\"name\":\"ws\"}" ];
  validate "v08" PW.Hosted_open_responses [ "{\"type\":\"image_generation\"}" ];
  validate "v09" PW.Hosted_alibaba_responses [ "{\"type\":\"web_extractor\"}" ];
  validate "v10" PW.Hosted_alibaba_responses [ "{\"type\":\"image_generation\"}" ];
  validate "v11" PW.Hosted_alibaba_responses [ "{}" ];
  validate "v12" PW.Hosted_meta_responses [ "{\"type\":\"image_generation\"}" ];
  validate "v13" PW.Hosted_meta_responses [ "{\"type\":\"code_interpreter\"}" ];
  validate "v14" PW.Hosted_meta_messages [ "{\"type\":\"web_search\"}" ];
  validate "v15" PW.Hosted_meta_messages [ "{\"type\":\"image_generation\"}" ];
  validate "v16" PW.Hosted_meta_messages [ "{}" ];
  validate "v17" PW.Hosted_anthropic
    [ "{\"type\":\"web_search_20250305\",\"name\":\"web_search\"}" ];
  validate "v18" PW.Hosted_anthropic [ "{\"type\":\"web_search_20250305\"}" ];
  validate "v19" PW.Hosted_anthropic
    [ "{\"type\":\"web_search\",\"name\":\"web_search\"}" ];
  validate "v20" PW.Hosted_anthropic [ "{\"name\":\"web_search\"}" ];
  validate "v21" PW.Hosted_gemini [ "{\"googleSearch\":{}}" ];
  validate "v22" PW.Hosted_gemini [ "{\"functionDeclarations\":[]}" ];
  validate "v23" PW.Hosted_gemini [ "5" ];
  validate "v24" PW.Hosted_bedrock [ "{\"toolSpec\":{\"name\":\"t\"}}" ];
  validate "v25" PW.Hosted_bedrock [ "{\"systemTool\":{\"name\":\"nova_grounding\"}}" ];
  validate "v26" PW.Hosted_bedrock [ "{\"type\":\"web_search\"}" ];
  validate "v27" PW.Hosted_responses
    [
      "{\"type\":\"namespace\",\"name\":\"ns\",\"tools\":[{\"type\":\"function\",\"name\":\"f\",\"parameters\":{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"string\"}}}}]}";
    ];
  validate "v28" PW.Hosted_responses
    [
      "{\"type\":\"namespace\",\"name\":\"ns\",\"description\":\"Custom.\",\"tools\":[{\"type\":\"function\",\"name\":\"f\",\"input_schema\":{\"properties\":{}}}]}";
    ];
  validate "v29" PW.Hosted_responses
    [
      "{\"type\":\"namespace\",\"name\":\"outer\",\"tools\":[{\"type\":\"namespace\",\"name\":\"inner\",\"tools\":[{\"type\":\"function\",\"name\":\"deep\",\"inputSchema\":{\"type\":\"object\"}}]},{\"type\":\"function\",\"name\":\"top\"}]}";
    ];
  validate "v30" PW.Hosted_responses [ "{\"type\":\"namespace\",\"name\":\"ns\"}" ];
  validate "v31" PW.Hosted_responses
    [ "{\"type\":\"namespace\",\"name\":\"ns\",\"tools\":[7,\"x\"]}" ];
  validate "v32" PW.Hosted_responses
    [
      "{\"type\":\"namespace\",\"name\":\"ns\",\"description\":\"\",\"tools\":[{\"type\":\"function\",\"name\":\"f\",\"parameters\":{\"type\":\"object\"},\"input_schema\":{\"type\":\"string\"}}]}";
    ];
  case "v33";
  raised (fun () ->
      line
        (show_msg
           (PW.project_namespace ~model_id:"gpt-6" (msg_of_text "5"))));
  case "v34";
  line
    (show_msg
       (PW.project_namespace ~model_id:"gemini-2.5-pro"
          (msg_of_text
             "{\"type\":\"namespace\",\"name\":\"ns\",\"tools\":[{\"type\":\"function\",\"name\":\"f\",\"parameters\":{\"type\":\"object\",\"properties\":{\"a\":{\"type\":\"array\",\"items\":[{\"type\":\"string\"}]}}}}]}")))

let cases_x () =
  let ov label reasoning_updates settings =
    case label;
    let model : Models_catalog.model_info =
      { capabilities = { reasoning_updates } }
    in
    line (show_opt_bool (PW.effort_override model settings))
  in
  ov "x01" (Some true) None;
  ov "x02" (Some false)
    (Some (Json.parse_exn "{\"compatibility\":{\"supportsEffortUpdates\":true}}"));
  ov "x03" None
    (Some (Json.parse_exn "{\"compatibility\":{\"supportsEffortUpdates\":true}}"));
  ov "x04" None
    (Some (Json.parse_exn "{\"compatibility\":{\"supportsEffortUpdates\":false}}"));
  ov "x05" None
    (Some (Json.parse_exn "{\"compatibility\":{\"supportsEffortUpdates\":\"yes\"}}"));
  ov "x06" None (Some (Json.parse_exn "{\"compatibility\":[]}"));
  ov "x07" None None;
  case "x08";
  line
    (if PW.anthropic_server_tool "web_search_20250305" then "true" else "false");
  case "x09";
  line (if PW.anthropic_server_tool "a_12345678" then "true" else "false");
  case "x10";
  line (if PW.anthropic_server_tool "_12345678" then "true" else "false");
  case "x11";
  line (if PW.anthropic_server_tool "web_search_2025030x" then "true" else "false");
  case "x12";
  line (if PW.anthropic_server_tool "web_search20250305" then "true" else "false")

let () =
  cases_j ();
  cases_d ();
  cases_s ();
  cases_p ();
  cases_a ();
  cases_e ();
  cases_n ();
  cases_h ();
  cases_o ();
  cases_v ();
  cases_x ()
