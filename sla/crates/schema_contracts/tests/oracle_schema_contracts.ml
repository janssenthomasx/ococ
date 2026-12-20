(* Differential oracle for schema_contracts: compiles the
   real lib/schema_contracts.ml with lib/json.ml,
   lib/model_ref.ml and lib/message.ml verbatim from
   oracle_src/ and mirrors schema_contracts_harness.sla
   case for case. *)
open Schema_contracts

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label value
let bool_s b = if b then "1" else "0"
let j text = match Json.parse text with Ok v -> v | Error _ -> Json.Null
let js v = Json.to_string v
let res_json = function
  | Ok v -> "ok:" ^ js v
  | Error e -> "err:" ^ esc e
let res_str = function
  | Ok v -> "ok:" ^ esc v
  | Error e -> "err:" ^ esc e
let strs items = String.concat "," (List.map esc items)
let f64_s f =
  if Float.is_nan f then "nan"
  else Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let target_s = function
  | Ok t ->
      let head =
        match t with
        | Session_target s -> "ok:session:" ^ esc s
        | Subagent_target { subagent; model } ->
            "ok:subagent:" ^ esc subagent ^ ":"
            ^ (match model with Some m -> esc m | None -> "-")
      in
      head ^ "|" ^ js (automation_target_encode t)
  | Error e -> "err:" ^ esc e
let action_s = function
  | Some (a : go_action) -> esc a.kind ^ "@" ^ esc a.url
  | None -> "-"
let opt_s = function Some v -> esc v | None -> "-"
let refusal_s = function
  | None -> "none"
  | Some (g : go_refusal) ->
      "some:"
      ^ String.concat "|"
          [ opt_s g.workspace; opt_s g.reason;
            (match g.resumes_at_ms with
             | Some ms -> f64_s ms
             | None -> "-");
            opt_s g.limit_name; opt_s g.product; opt_s g.source;
            action_s g.action; action_s g.secondary ]
let entries_s entries =
  String.concat ";"
    (List.map
       (fun (key, (d : event_definition)) ->
         key ^ ":" ^ esc d.type_ ^ ":"
         ^ (match d.durable with
            | Some (aggregate, version) ->
                esc aggregate ^ ":" ^ string_of_int version
            | None -> "-"))
       entries)

let field_probe v =
  String.concat "|"
    (List.map
       (fun name ->
         (match field name v with Some fv -> js fv | None -> "-")
         ^ "/"
         ^ (match string_field name v with Some sv -> esc sv | None -> "-"))
       [ "type"; "session"; "missing" ])

let () =
  line "const_vcs_sources" (strs vcs_base_sources);
  line "const_vcs_modes" (strs vcs_modes);
  line "const_finish" (strs finish_reasons);
  line "const_compat" (strs model_compatibility_fields);
  line "const_realtime_auth" (strs realtime_auth_values);
  line "const_policy_actions" (strs policy_actions);
  line "const_go_kinds" (strs go_action_kinds);
  line "const_legacy_session" (strs legacy_session_event_types);
  line "const_legacy_transient" (strs legacy_transient_event_types);
  line "const_session_error_id" (esc session_error_identifier);
  line "const_flag_wildcard" (esc flag_wildcard);
  line "const_inventory" (string_of_int (List.length (event_inventory ())));
  let created = workspace_id_create () in
  line "ws_create_shape"
    (String.sub created 0 4 ^ ":" ^ string_of_int (String.length created)
     ^ ":" ^ bool_s (is_workspace_id created));
  line "hns0" (bool_s (has_non_space ("")));
  line "hns1" (bool_s (has_non_space (" ")));
  line "hns2" (bool_s (has_non_space ("  x  ")));
  line "hns3" (bool_s (has_non_space ("\t\n\r")));
  line "hns4" (bool_s (has_non_space ("a")));
  line "hns5" (bool_s (has_non_space (" \t x")));
  line "hns6" (bool_s (has_non_space (String.make 1 (Char.chr 11))));
  line "hns7" (bool_s (has_non_space (String.make 1 (Char.chr 12))));
  line "hns8" (bool_s (has_non_space (" " ^ String.make 1 (Char.chr 11) ^ " ")));
  line "col0" (esc (agent_color_encode ("")));
  line "col1" (esc (agent_color_encode ("red")));
  line "col2" (esc (agent_color_encode ("#fff")));
  line "col3" (esc (agent_color_encode ("not a color")));
  line "col4" (esc (agent_color_encode ("tab\there")));
  line "amv0" (bool_s (automation_model_valid ("p/m")));
  line "amv1" (bool_s (automation_model_valid ("p/m#v")));
  line "amv2" (bool_s (automation_model_valid ("p/a/b")));
  line "amv3" (bool_s (automation_model_valid ("p/a/b#v")));
  line "amv4" (bool_s (automation_model_valid ("bad")));
  line "amv5" (bool_s (automation_model_valid ("p/")));
  line "amv6" (bool_s (automation_model_valid ("/m")));
  line "amv7" (bool_s (automation_model_valid ("p/m#")));
  line "amv8" (bool_s (automation_model_valid ("p#x/m")));
  line "amv9" (bool_s (automation_model_valid ("")));
  line "amv10" (bool_s (automation_model_valid ("p/m#v#w")));
  line "amv11" (bool_s (automation_model_valid ("#")));
  line "amv12" (bool_s (automation_model_valid ("/")));
  line "amv13" (bool_s (automation_model_valid ("p//m")));
  line "amv14" (bool_s (automation_model_valid ("a b/c d")));
  line "wid0" (bool_s (is_workspace_id ("wrk_a")));
  line "wid1" (bool_s (is_workspace_id ("wrk_")));
  line "wid2" (bool_s (is_workspace_id ("wrk")));
  line "wid3" (bool_s (is_workspace_id ("wrk_A-1_z")));
  line "wid4" (bool_s (is_workspace_id ("org_a")));
  line "wid5" (bool_s (is_workspace_id ("wrk_a b")));
  line "wid6" (bool_s (is_workspace_id ("wrk_a.b")));
  line "wid7" (bool_s (is_workspace_id ("WRK_a")));
  line "wid8" (bool_s (is_workspace_id ("wrk__")));
  line "wid9" (bool_s (is_workspace_id ("wrk_-")));
  line "wid10" (bool_s (is_workspace_id ("xwrk_a")));
  line "wid11" (bool_s (is_workspace_id ("wrk_a/b")));
  line "gwv0" (bool_s (go_workspace_valid ("org_a")));
  line "gwv1" (bool_s (go_workspace_valid ("wrk_a")));
  line "gwv2" (bool_s (go_workspace_valid ("org_")));
  line "gwv3" (bool_s (go_workspace_valid ("wrk_")));
  line "gwv4" (bool_s (go_workspace_valid ("org")));
  line "gwv5" (bool_s (go_workspace_valid ("team_a")));
  line "gwv6" (bool_s (go_workspace_valid ("org_a-b_C9")));
  line "gwv7" (bool_s (go_workspace_valid ("org_a.b")));
  line "gwv8" (bool_s (go_workspace_valid ("ORG_a")));
  line "gwv9" (bool_s (go_workspace_valid ("org_a b")));
  line "flg0" (bool_s (flag_registry_contains ("all")));
  line "flg1" (bool_s (flag_registry_contains ("all_flags")));
  line "flg2" (bool_s (flag_registry_contains ("foo")));
  line "flg3" (bool_s (flag_registry_contains ("")));
  line "flg4" (bool_s (flag_registry_contains ("ALL")));
  line "flg5" (bool_s (flag_registry_contains ("all_")));
  line "flg6" (bool_s (flag_registry_contains ("all_flags2")));
  let texts = [
    "null";
    "true";
    "false";
    "0";
    "-1";
    "3.14";
    "\"\"";
    "\"x\"";
    "[]";
    "[1,2]";
    "{}";
    "{\"session\":\"s1\"}";
    "{\"session\":\"\"}";
    "{\"session\":1}";
    "{\"session\":\"s\",\"x\":1}";
    "{\"session\":\"s\",\"subagent\":\"a\"}";
    "{\"subagent\":\"a\"}";
    "{\"subagent\":\"\"}";
    "{\"subagent\":\"a\",\"model\":\"p/m\"}";
    "{\"subagent\":\"a\",\"model\":\"p/m#v\"}";
    "{\"subagent\":\"a\",\"model\":\"bad\"}";
    "{\"subagent\":\"a\",\"model\":\"\"}";
    "{\"subagent\":\"a\",\"model\":null}";
    "{\"subagent\":\"a\",\"model\":\"p/\"}";
    "{\"subagent\":\"a\",\"model\":\"/m\"}";
    "{\"subagent\":\"a\",\"model\":\"p/m#\"}";
    "{\"subagent\":\"a\",\"model\":\"p#x/m\"}";
    "{\"subagent\":\"a\",\"extra\":1}";
    "{\"type\":\"event\",\"server\":\"s\",\"event\":\"e\"}";
    "{\"type\":\"event\",\"server\":\"s\",\"event\":\"e\",\"args\":{}}";
    "{\"type\":\"event\",\"server\":\"s\",\"event\":\"e\",\"args\":{\"a\":1}}";
    "{\"type\":\"event\",\"server\":\"s\",\"event\":\"e\",\"args\":null}";
    "{\"type\":\"event\",\"server\":\"s\",\"event\":\"e\",\"args\":[]}";
    "{\"type\":\"event\",\"server\":\"\",\"event\":\"e\"}";
    "{\"type\":\"event\",\"server\":\"s\"}";
    "{\"type\":\"event\",\"event\":\"e\"}";
    "{\"type\":\"at\",\"at\":\"2027-01-01\"}";
    "{\"type\":\"every\",\"ms\":5}";
    "{\"type\":\"cron\",\"expr\":\"* * * * *\"}";
    "{\"type\":\"at\"}";
    "{\"type\":\"bogus\"}";
    "{\"type\":1}";
    "{\"server\":\"s\",\"event\":\"e\"}";
    "{\"state\":\"x\"}";
    "{\"state\":1,\"done\":true}";
    "{\"done\":false}";
    "{\"done\":null}";
    "{\"done\":\"yes\"}";
    "{\"send\":{\"prompt\":\"hi\"}}";
    "{\"send\":{\"prompt\":\"  \"}}";
    "{\"send\":{\"prompt\":\"\"}}";
    "{\"send\":{}}";
    "{\"send\":null}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":{\"subagent\":\"a\"}}}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":{\"subagent\":\" \"}}}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":{\"subagent\":\"a\",\"model\":\"p/m\"}}}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":{\"subagent\":\"a\",\"model\":\"bad\"}}}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":{\"subagent\":\"a\",\"model\":2}}}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":{\"model\":\"p/m\"}}}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":null}}";
    "{\"send\":{\"prompt\":\"hi\",\"extra\":1}}";
    "{\"send\":{\"prompt\":\"hi\",\"to\":{\"subagent\":\"a\",\"x\":1}}}";
    "{\"state\":\"done\",\"done\":true,\"send\":{\"prompt\":\"go\"},\"extra\":1}";
    "{\"name\":\"main\",\"ref\":\"abc\",\"source\":\"reflog\"}";
    "{\"name\":\"\",\"ref\":\"\",\"source\":\"default\"}";
    "{\"name\":\"main\",\"ref\":\"abc\",\"source\":\"other\"}";
    "{\"name\":\"main\",\"source\":\"reflog\"}";
    "{\"name\":1,\"ref\":\"a\",\"source\":\"reflog\"}";
    "{\"name\":\"m\",\"ref\":\"r\",\"source\":\"reflog\",\"extra\":[1]}";
    "{\"projectID\":\"p1\"}";
    "{\"projectID\":\"\"}";
    "{\"projectID\":1}";
    "{\"projectID\":\"p\",\"strategy\":\"s\"}";
    "{\"projectID\":\"p\",\"location\":null}";
    "{\"projectID\":\"p\",\"directory\":\"/d\"}";
    "{\"directory\":\"/d\"}";
    "{\"directory\":\"/d\",\"strategy\":\"copy\"}";
    "{\"directory\":\"/d\",\"strategy\":1}";
    "{\"type\":\"E\",\"message\":\"m\"}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":200}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":100}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":599}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":99}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":600}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":200.0}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":200.5}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":\"200\"}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":null}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":2e2}";
    "{\"type\":\"E\",\"message\":\"m\",\"response\":{\"body\":\"b\",\"extra\":1}}";
    "{\"type\":\"E\",\"message\":\"m\",\"response\":{\"body\":\"\"}}";
    "{\"type\":\"E\",\"message\":\"m\",\"response\":{}}";
    "{\"type\":\"E\",\"message\":\"m\",\"response\":\"b\"}";
    "{\"type\":\"E\",\"message\":\"m\",\"response\":null}";
    "{\"type\":\"E\",\"message\":\"m\",\"retryAfterMs\":0}";
    "{\"type\":\"E\",\"message\":\"m\",\"retryAfterMs\":1500}";
    "{\"type\":\"E\",\"message\":\"m\",\"retryAfterMs\":-1}";
    "{\"type\":\"E\",\"message\":\"m\",\"retryAfterMs\":1.5}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":500,\"response\":{\"body\":\"x\"},\"retryAfterMs\":9,\"future\":{\"z\":1}}";
    "{\"type\":\"E\",\"message\":\"m\",\"status\":99,\"response\":{},\"retryAfterMs\":-1}";
    "{\"type\":\"E\",\"message\":\"m\",\"response\":{},\"retryAfterMs\":-1}";
    "{\"type\":\"E\",\"message\":\"m\",\"retryAfterMs\":\"9\"}";
    "{\"type\":\"E\"}";
    "{\"message\":\"m\"}";
    "{\"type\":1,\"message\":\"m\"}";
    "{\"type\":\"\",\"message\":\"\"}";
    "{\"finish\":\"content-filter\"}";
    "{\"finish\":\"stop\"}";
    "{\"finish\":null}";
    "{\"finish\":1}";
    "{\"other\":1}";
    "{\"reasoningField\":\"r\",\"requireReasoning\":true}";
    "{\"reasoningField\":\"r\",\"bogus\":1}";
    "{\"maxTokensField\":\"max_tokens\"}";
    "{\"supportsEffortUpdates\":false,\"supportsThinkingBlockBinding\":true,\"requireFinishReason\":1,\"requireAssistantAfterTool\":null,\"requireSignature\":\"x\"}";
    "{\"type\":\"native\"}";
    "{\"type\":\"summary\",\"x\":1}";
    "{\"type\":\"other\"}";
    "{\"protocol\":\"ws\"}";
    "{\"protocol\":\"\"}";
    "{\"protocol\":\"ws\",\"auth\":\"ephemeral\"}";
    "{\"protocol\":\"ws\",\"auth\":\"none\"}";
    "{\"protocol\":\"ws\",\"auth\":\"direct\"}";
    "{\"protocol\":\"ws\",\"auth\":\"bogus\"}";
    "{\"protocol\":\"ws\",\"auth\":null}";
    "{\"auth\":\"none\"}";
    "{\"protocol\":1}";
    "{\"action\":\"provider.use\",\"resource\":\"openai\",\"effect\":\"allow\"}";
    "{\"action\":\"tool.use\",\"resource\":\"bash\",\"effect\":\"deny\"}";
    "{\"action\":\"integration.use\",\"resource\":\"mcp:server1\",\"effect\":\"allow\"}";
    "{\"action\":\"integration.use\",\"resource\":\"skill:foo\",\"effect\":\"deny\"}";
    "{\"action\":\"integration.use\",\"resource\":\"plugin:bar:baz\",\"effect\":\"allow\"}";
    "{\"action\":\"integration.use\",\"resource\":\"other:x\",\"effect\":\"allow\"}";
    "{\"action\":\"integration.use\",\"resource\":\"mcp:\",\"effect\":\"allow\"}";
    "{\"action\":\"integration.use\",\"resource\":\":x\",\"effect\":\"allow\"}";
    "{\"action\":\"integration.use\",\"resource\":\"nocolon\",\"effect\":\"allow\"}";
    "{\"action\":\"mcp.use\",\"resource\":\"mcp:x\",\"effect\":\"allow\"}";
    "{\"action\":\"bogus.use\",\"resource\":\"x\",\"effect\":\"allow\"}";
    "{\"action\":\"tool.use\",\"resource\":\"x\",\"effect\":\"maybe\"}";
    "{\"action\":\"tool.use\",\"resource\":\"x\"}";
    "{\"action\":\"tool.use\",\"resource\":\"x\",\"effect\":\"allow\",\"extra\":1}";
    "{\"action\":\"experimental.tool.auto\",\"resource\":\"\",\"effect\":\"deny\"}";
    "{\"action\":\"experimental.permission.save\",\"resource\":\"r\",\"effect\":\"allow\"}";
    "{\"action\":\"experimental.server.pair\",\"resource\":\"r\",\"effect\":\"allow\"}";
    "{\"action\":\"integration.connect\",\"resource\":\"r\",\"effect\":\"allow\"}";
    "{\"action\":\"skill.use\",\"resource\":\"r\",\"effect\":\"allow\"}";
    "{\"action\":\"plugin.use\",\"resource\":\"r\",\"effect\":\"allow\"}";
    "{\"action\":\"websearch.use\",\"resource\":\"r\",\"effect\":\"allow\"}";
    "[{\"action\":\"tool.use\",\"resource\":\"x\",\"effect\":\"allow\"}]";
    "[{\"action\":\"tool.use\",\"resource\":\"x\",\"effect\":\"allow\"},{\"action\":\"bad\",\"resource\":\"x\",\"effect\":\"allow\"}]";
    "[{\"action\":\"integration.use\",\"resource\":\"skill:s\",\"effect\":\"deny\"},{\"action\":\"tool.use\",\"resource\":\"y\",\"effect\":\"allow\"}]";
    "{\"directory\":\"/work\"}";
    "{\"directory\":\"  \"}";
    "{\"directory\":\"\"}";
    "{\"directory\":\"\\t\\n\"}";
    "{\"directory\":\" x \"}";
    "{\"directory\":1}";
    "{\"provider\":\"exa\"}";
    "{\"provider\":\"\"}";
    "{\"provider\":\"random\"}";
    "{\"provider\":1}";
    "{\"provider\":\"exa\",\"extra\":2}";
    "{\"resources\":[],\"templates\":[]}";
    "{\"resources\":[{\"server\":\"s\",\"name\":\"n\",\"uri\":\"u\"}],\"templates\":[{\"server\":\"s\",\"name\":\"n\",\"uriTemplate\":\"t\"}]}";
    "{\"resources\":[{\"server\":\"s\",\"name\":\"n\"}],\"templates\":[]}";
    "{\"resources\":[{\"server\":\"s\",\"name\":\"n\",\"uri\":1}],\"templates\":[]}";
    "{\"resources\":[],\"templates\":[{\"server\":\"s\",\"name\":\"n\",\"uri\":\"u\"}]}";
    "{\"resources\":{},\"templates\":[]}";
    "{\"resources\":[]}";
    "{\"resources\":[1],\"templates\":[]}";
    "{\"resources\":[{\"server\":\"\",\"name\":\"\",\"uri\":\"\",\"extra\":1}],\"templates\":[]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[{\"type\":\"text\",\"text\":\"hi\"}]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[{\"type\":\"blob\",\"blob\":\"AA==\"}]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[{\"type\":\"text\"}]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[{\"type\":\"blob\",\"text\":\"hi\"}]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[{\"type\":\"other\",\"text\":\"hi\"}]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[{\"text\":\"hi\"}]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":{}}";
    "{\"server\":\"s\",\"contents\":[]}";
    "{\"server\":\"s\",\"uri\":\"u\",\"contents\":[1]}";
    "{\"a\":null,\"b\":1,\"c\":null}";
    "{\"a\":{\"x\":null},\"b\":[null]}";
    "{\"args\":null,\"type\":\"event\"}";
    "\"stop\"";
    "\"length\"";
    "\"tool-calls\"";
    "\"content-filter\"";
    "\"error\"";
    "\"unknown\"";
    "\"bogus\"";
    "\"working\"";
    "\"branch\"";
    "\"committed\"";
    "\"main\"";
    "\"reasoning_content\"";
    "\" \"";
  ] in
  List.iteri (fun i text -> line ("trg" ^ string_of_int i) (res_json (automation_trigger_decode (j text)))) texts;
  List.iteri (fun i text -> line ("cod" ^ string_of_int i) (res_json (automation_code_result_decode (j text)))) texts;
  List.iteri (fun i text -> line ("vcs" ^ string_of_int i) (res_json (vcs_base_decode (j text)))) texts;
  List.iteri (fun i text -> line ("wtc" ^ string_of_int i) (res_json (worktree_create_input_decode (j text)))) texts;
  List.iteri (fun i text -> line ("wtr" ^ string_of_int i) (res_json (worktree_remove_input_decode (j text)))) texts;
  List.iteri (fun i text -> line ("wtd" ^ string_of_int i) (res_json (worktree_directory_decode (j text)))) texts;
  List.iteri (fun i text -> line ("ser" ^ string_of_int i) (res_json (session_error_decode (j text)))) texts;
  List.iteri (fun i text -> line ("stf" ^ string_of_int i) (res_json (step_failed_decode (j text)))) texts;
  List.iteri (fun i text -> line ("mcp" ^ string_of_int i) (res_json (model_compatibility_decode (j text)))) texts;
  List.iteri (fun i text -> line ("pco" ^ string_of_int i) (res_json (provider_compaction_decode (j text)))) texts;
  List.iteri (fun i text -> line ("rea" ^ string_of_int i) (res_json (model_realtime_decode (j text)))) texts;
  List.iteri (fun i text -> line ("pol" ^ string_of_int i) (res_json (policy_decode (j text)))) texts;
  List.iteri (fun i text -> line ("pls" ^ string_of_int i) (res_json (policies_decode (j text)))) texts;
  List.iteri (fun i text -> line ("cwt" ^ string_of_int i) (res_json (config_worktree_decode (j text)))) texts;
  List.iteri (fun i text -> line ("cws" ^ string_of_int i) (res_json (config_websearch_decode (j text)))) texts;
  List.iteri (fun i text -> line ("mct" ^ string_of_int i) (res_json (mcp_resource_catalog_decode (j text)))) texts;
  List.iteri (fun i text -> line ("mcc" ^ string_of_int i) (res_json (mcp_resource_content_decode (j text)))) texts;
  List.iteri (fun i text -> line ("vmd" ^ string_of_int i) (res_str (vcs_mode_decode (j text)))) texts;
  List.iteri (fun i text -> line ("fin" ^ string_of_int i) (res_str (finish_reason_decode (j text)))) texts;
  List.iteri (fun i text -> line ("rsn" ^ string_of_int i) (res_str (reasoning_field_decode (j text)))) texts;
  List.iteri (fun i text -> line ("tgt" ^ string_of_int i) (target_s (automation_target_decode (j text)))) texts;
  List.iteri (fun i text -> line ("ten" ^ string_of_int i) (js (automation_trigger_encode (j text)))) texts;
  List.iteri (fun i text -> line ("fld" ^ string_of_int i) (field_probe (j text))) texts;
  line "ope0" (js (worktree_operation_error_encode ~message:"boom" ()));
  line "ope1" (js (worktree_operation_error_encode ~message:"boom" ~force_required:true ()));
  line "ope2" (js (worktree_operation_error_encode ~message:"x y" ~force_required:false ()));
  line "ope3" (js (worktree_operation_error_encode ~message:"" ()));
  line "syn0" (js (event_log_synced_encode ~aggregate_id:"agg1" ()));
  line "syn1" (js (event_log_synced_encode ~aggregate_id:"agg1" ~seq:(0) ()));
  line "syn2" (js (event_log_synced_encode ~aggregate_id:"agg1" ~seq:(-5) ()));
  line "syn3" (js (event_log_synced_encode ~aggregate_id:"agg1" ~seq:(42) ()));
  line "syn4" (js (event_log_synced_encode ~aggregate_id:"agg1" ~seq:(9007199254740991) ()));
  line "synx" (js (event_log_synced_encode ~aggregate_id:"" ~seq:0 ()));
  line "tenc0" (js (automation_target_encode (Session_target "s1")));
  line "tenc1" (js (automation_target_encode (Subagent_target { subagent = "sub"; model = None })));
  line "tenc2" (js (automation_target_encode (Subagent_target { subagent = "sub"; model = Some "p/m" })));
  line "tok0" (f64_s (token_usage_total { input = 0.0; output = 0.0; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 }));
  line "tok1" (f64_s (token_usage_total { input = 1.0; output = 2.0; reasoning = 3.0; cache_read = 4.0; cache_write = 5.0 }));
  line "tok2" (f64_s (token_usage_total { input = 0.1; output = 0.2; reasoning = 0.3; cache_read = 0.4; cache_write = 0.5 }));
  line "tok3" (f64_s (token_usage_total { input = -1.5; output = 2.5; reasoning = -0.0; cache_read = 0.0; cache_write = 100.25 }));
  line "tok4" (f64_s (token_usage_total { input = 1e308; output = 1e308; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 }));
  line "tok5" (f64_s (token_usage_total { input = infinity; output = 1.0; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 }));
  line "tok6" (f64_s (token_usage_total { input = nan; output = 1.0; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 }));
  line "tok7" (f64_s (token_usage_total { input = infinity; output = neg_infinity; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 }));
  line "tok8" (f64_s (token_usage_total { input = 9007199254740992.0; output = 1.0; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 }));
  line "tok9" (f64_s (token_usage_total { input = 5e-324; output = 5e-324; reasoning = 0.0; cache_read = 0.0; cache_write = 0.0 }));
  line "evl0" (entries_s (event_latest []));
  line "evd0" (entries_s (event_durable_map []));
  line "evl1" (entries_s (event_latest [ephemeral_definition "a"]));
  line "evd1" (entries_s (event_durable_map [ephemeral_definition "a"]));
  line "evl2" (entries_s (event_latest [durable_definition "a" ~aggregate:"agg" ~version:(1)]));
  line "evd2" (entries_s (event_durable_map [durable_definition "a" ~aggregate:"agg" ~version:(1)]));
  line "evl3" (entries_s (event_latest [durable_definition "a" ~aggregate:"agg" ~version:(1); durable_definition "a" ~aggregate:"agg" ~version:(2); durable_definition "a" ~aggregate:"agg" ~version:(1)]));
  line "evd3" (entries_s (event_durable_map [durable_definition "a" ~aggregate:"agg" ~version:(1); durable_definition "a" ~aggregate:"agg" ~version:(2); durable_definition "a" ~aggregate:"agg" ~version:(1)]));
  line "evl4" (entries_s (event_latest [durable_definition "a" ~aggregate:"agg" ~version:(2); durable_definition "b" ~aggregate:"agg" ~version:(1); durable_definition "a" ~aggregate:"agg" ~version:(3); ephemeral_definition "c"; durable_definition "b" ~aggregate:"agg" ~version:(1)]));
  line "evd4" (entries_s (event_durable_map [durable_definition "a" ~aggregate:"agg" ~version:(2); durable_definition "b" ~aggregate:"agg" ~version:(1); durable_definition "a" ~aggregate:"agg" ~version:(3); ephemeral_definition "c"; durable_definition "b" ~aggregate:"agg" ~version:(1)]));
  line "evl5" (entries_s (event_latest [durable_definition "x" ~aggregate:"g" ~version:(0); durable_definition "x" ~aggregate:"g" ~version:(-1); durable_definition "x" ~aggregate:"h" ~version:(0)]));
  line "evd5" (entries_s (event_durable_map [durable_definition "x" ~aggregate:"g" ~version:(0); durable_definition "x" ~aggregate:"g" ~version:(-1); durable_definition "x" ~aggregate:"h" ~version:(0)]));
  line "evl6" (entries_s (event_latest [durable_definition "s.created" ~aggregate:"session" ~version:(1); durable_definition "s.updated" ~aggregate:"session" ~version:(2); durable_definition "s.created" ~aggregate:"session" ~version:(5)]));
  line "evd6" (entries_s (event_durable_map [durable_definition "s.created" ~aggregate:"session" ~version:(1); durable_definition "s.updated" ~aggregate:"session" ~version:(2); durable_definition "s.created" ~aggregate:"session" ~version:(5)]));
  line "iso0" (match parse_iso_ms "2027-01-10T00:00:00.000Z" with Some ms -> f64_s ms | None -> "none");
  line "iso1" (match parse_iso_ms "2027-01-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso2" (match parse_iso_ms "1970-01-01T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso3" (match parse_iso_ms "1970-01-01T00:00:00.001Z" with Some ms -> f64_s ms | None -> "none");
  line "iso4" (match parse_iso_ms "1969-12-31T23:59:59.999Z" with Some ms -> f64_s ms | None -> "none");
  line "iso5" (match parse_iso_ms "2024-02-29T12:34:56.789Z" with Some ms -> f64_s ms | None -> "none");
  line "iso6" (match parse_iso_ms "2023-02-29T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso7" (match parse_iso_ms "0001-01-01T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso8" (match parse_iso_ms "0000-01-01T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso9" (match parse_iso_ms "9999-12-31T23:59:59.999Z" with Some ms -> f64_s ms | None -> "none");
  line "iso10" (match parse_iso_ms "2027-13-01T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso11" (match parse_iso_ms "2027-00-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso12" (match parse_iso_ms "2027-01-32T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso13" (match parse_iso_ms "2027-01-00T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso14" (match parse_iso_ms "2027-01-10T24:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso15" (match parse_iso_ms "2027-01-10T00:60:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso16" (match parse_iso_ms "2027-01-10T00:00:60Z" with Some ms -> f64_s ms | None -> "none");
  line "iso17" (match parse_iso_ms "2027-01-10 00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso18" (match parse_iso_ms "2027/01/10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso19" (match parse_iso_ms "2027-01-10t00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso20" (match parse_iso_ms "2027-01-10T00:00:00" with Some ms -> f64_s ms | None -> "none");
  line "iso21" (match parse_iso_ms "2027-01-10T00:00:0" with Some ms -> f64_s ms | None -> "none");
  line "iso22" (match parse_iso_ms "2027-01-10" with Some ms -> f64_s ms | None -> "none");
  line "iso23" (match parse_iso_ms "" with Some ms -> f64_s ms | None -> "none");
  line "iso24" (match parse_iso_ms "2027-01-10T00:00:00.5Z" with Some ms -> f64_s ms | None -> "none");
  line "iso25" (match parse_iso_ms "2027-01-10T00:00:00.05Z" with Some ms -> f64_s ms | None -> "none");
  line "iso26" (match parse_iso_ms "2027-01-10T00:00:00.005Z" with Some ms -> f64_s ms | None -> "none");
  line "iso27" (match parse_iso_ms "2027-01-10T00:00:00.123456Z" with Some ms -> f64_s ms | None -> "none");
  line "iso28" (match parse_iso_ms "2027-01-10T00:00:00.9999Z" with Some ms -> f64_s ms | None -> "none");
  line "iso29" (match parse_iso_ms "2027-01-10T00:00:00.Z" with Some ms -> f64_s ms | None -> "none");
  line "iso30" (match parse_iso_ms "2027-01-10T00:00:00+09:00" with Some ms -> f64_s ms | None -> "none");
  line "iso31" (match parse_iso_ms "2027-01-10T00:00:00XYZ" with Some ms -> f64_s ms | None -> "none");
  line "iso32" (match parse_iso_ms "2027-01-10T00:00:00.123XYZ" with Some ms -> f64_s ms | None -> "none");
  line "iso33" (match parse_iso_ms "abcd-01-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso34" (match parse_iso_ms "+027-01-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso35" (match parse_iso_ms "-001-01-01T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso36" (match parse_iso_ms "0x10-01-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso37" (match parse_iso_ms "2027-+1-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso38" (match parse_iso_ms "2027-1_-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso39" (match parse_iso_ms "2_27-01-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso40" (match parse_iso_ms "_027-01-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso41" (match parse_iso_ms "2027-01-10T0a:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso42" (match parse_iso_ms "2027-01-10T00:00:0bZ" with Some ms -> f64_s ms | None -> "none");
  line "iso43" (match parse_iso_ms " 027-01-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso44" (match parse_iso_ms "2027--1-10T00:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "iso45" (match parse_iso_ms "2027-01-10T-1:00:00Z" with Some ms -> f64_s ms | None -> "none");
  line "gor0" (refusal_s (go_refusal_decode None));
  line "gor1" (refusal_s (go_refusal_decode (Some (""))));
  line "gor2" (refusal_s (go_refusal_decode (Some ("not json"))));
  line "gor3" (refusal_s (go_refusal_decode (Some ("null"))));
  line "gor4" (refusal_s (go_refusal_decode (Some ("[]"))));
  line "gor5" (refusal_s (go_refusal_decode (Some ("{}"))));
  line "gor6" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":null}"))));
  line "gor7" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{}}"))));
  line "gor8" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "lapsed" ^ String.make 1 (Char.chr 34) ^ "}}"))));
  line "gor9" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "bogus" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "source" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "balance" ^ String.make 1 (Char.chr 34) ^ "}}"))));
  line "gor10" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "none" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "source" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "go_balance" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "limitName" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "weekly" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "product" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "go-plus" ^ String.make 1 (Char.chr 34) ^ "}}"))));
  line "gor11" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "workspace" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "org_abc-1" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "upcoming" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "resumesAt" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "2027-01-10T00:00:00.000Z" ^ String.make 1 (Char.chr 34) ^ "}}"))));
  line "gor12" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "workspace" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "team_x" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "resumesAt" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "bogus" ^ String.make 1 (Char.chr 34) ^ "}}"))));
  line "gor13" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "workspace" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "wrk_9" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "product" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "go-teams" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "limitName" ^ String.make 1 (Char.chr 34) ^ ":5}}"))));
  line "gor14" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "paused" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "action" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "renew" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://opencode.ai/console" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor15" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "action" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "pay" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://app.opencode.ai/x?y=1" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor16" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "action" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "pay" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "http://opencode.ai/x" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor17" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "action" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "bogus" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://opencode.ai/x" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor18" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "action" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "upgrade" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://opencode.ai.evil.com/x" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor19" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "action" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "upgrade" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://evilopencode.ai/x" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor20" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "secondary" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "add_balance" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://a.b.opencode.ai" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor21" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "ended" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "source" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "other" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "resumesAt" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "2026-12-21T02:42:07.500Z" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "action" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "resume" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://opencode.ai" ^ String.make 1 (Char.chr 34) ^ "}," ^ String.make 1 (Char.chr 34) ^ "secondary" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "kind" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "extra_usage" ^ String.make 1 (Char.chr 34) ^ "," ^ String.make 1 (Char.chr 34) ^ "url" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "https://opencode.ai/go" ^ String.make 1 (Char.chr 34) ^ "}}}"))));
  line "gor22" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "other" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "lapsed" ^ String.make 1 (Char.chr 34) ^ "}}"))));
  line "gor23" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":[]}"))));
  line "gor24" (refusal_s (go_refusal_decode (Some ("// comment\n{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "lapsed" ^ String.make 1 (Char.chr 34) ^ ",}}"))));
  line "gor25" (refusal_s (go_refusal_decode (Some ("{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "lapsed" ^ String.make 1 (Char.chr 34) ^ "}} trailing"))));
  line "gor26" (refusal_s (go_refusal_decode (Some (String.make 1 (Char.chr 239) ^ String.make 1 (Char.chr 187) ^ String.make 1 (Char.chr 191) ^ "{" ^ String.make 1 (Char.chr 34) ^ "metadata" ^ String.make 1 (Char.chr 34) ^ ":{" ^ String.make 1 (Char.chr 34) ^ "reason" ^ String.make 1 (Char.chr 34) ^ ":" ^ String.make 1 (Char.chr 34) ^ "ended" ^ String.make 1 (Char.chr 34) ^ "}}"))));
  line "gac0" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://opencode.ai\"}")));
  line "gac1" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://opencode.ai/\"}")));
  line "gac2" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://opencode.ai:443/x\"}")));
  line "gac3" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://user@opencode.ai/x\"}")));
  line "gac4" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://user:pass@opencode.ai/x\"}")));
  line "gac5" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://.opencode.ai/x\"}")));
  line "gac6" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://a.opencode.ai\"}")));
  line "gac7" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://OPENCODE.AI/x\"}")));
  line "gac8" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://opencode.ai@evil.com/x\"}")));
  line "gac9" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://evil.com/@opencode.ai\"}")));
  line "gac10" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://\"}")));
  line "gac11" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https://a\"}")));
  line "gac12" (action_s (go_console_action (j "{\"kind\":\"renew\",\"url\":\"https:/opencode.ai\"}")));
  line "gac13" (action_s (go_console_action (j "{\"kind\":\"update_payment\",\"url\":\"https://opencode.ai/pay\"}")));
  line "gac14" (action_s (go_console_action (j "{\"kind\":\"extra_usage\",\"url\":\"https://opencode.ai/x\"}")));
  line "gac15" (action_s (go_console_action (j "{\"kind\":\"add_balance\",\"url\":\"https://opencode.ai/x\"}")));
  line "gac16" (action_s (go_console_action (j "{\"kind\":\"resume\",\"url\":\"https://opencode.ai/x\"}")));
  line "gac17" (action_s (go_console_action (j "{\"kind\":\"upgrade\",\"url\":\"https://opencode.ai/x\"}")));
  line "gac18" (action_s (go_console_action (j "{\"kind\":\"pay\"}")));
  line "gac19" (action_s (go_console_action (j "{\"url\":\"https://opencode.ai/x\"}")));
  line "gac20" (action_s (go_console_action (j "null")));
  line "gac21" (action_s (go_console_action (j "\"x\"")));
  line "gac22" (action_s (go_console_action (j "{\"kind\":1,\"url\":\"https://opencode.ai/x\"}")));
  line "gpl0" (esc (go_plan_name None));
  line "gpl1" (esc (go_plan_name (Some "go-teams")));
  line "gpl2" (esc (go_plan_name (Some "go-plus")));
  line "gpl3" (esc (go_plan_name (Some "go")));
  line "gpl4" (esc (go_plan_name (Some "GO-PLUS")));
  line "gpl5" (esc (go_plan_name (Some "")));
  line "gpg0" (esc (go_page None));
  line "gpg1" (esc (go_page (Some "org_abc")));
  line "gpg2" (esc (go_page (Some "wrk_1")));
  line "gpg3" (esc (go_page (Some "")));
  line "dup_target"
    (target_s
       (automation_target_decode
          (Json.Object
             [ ("session", Json.String "first");
               ("session", Json.String "second") ])));
  line "dup_target2"
    (target_s
       (automation_target_decode
          (Json.Object
             [ ("session", Json.String "s");
               ("subagent", Json.String "a");
               ("session", Json.String "s2") ])));
  line "dup_trig_enc"
    (js
       (automation_trigger_encode
          (Json.Object
             [ ("a", Json.Null); ("a", Json.Number "1");
               ("b", Json.Null) ])));
  line "dup_policy"
    (res_json
       (policy_decode
          (Json.Object
             [ ("action", Json.String "tool.use");
               ("action", Json.String "bad.use");
               ("resource", Json.String "x");
               ("effect", Json.String "allow") ])));
  line "dup_trigger"
    (res_json
       (automation_trigger_decode
          (Json.Object
             [ ("type", Json.String "event");
               ("type", Json.String "at");
               ("server", Json.String "s");
               ("event", Json.String "e") ])));
  line "dup_wtc"
    (res_json
       (worktree_create_input_decode
          (Json.Object
             [ ("projectID", Json.String "p");
               ("strategy", Json.Null);
               ("strategy", Json.String "x") ])));
  line "raw0"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "200");
               ("retryAfterMs", Json.Number "200") ])));
  line "raw1"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "0200");
               ("retryAfterMs", Json.Number "0200") ])));
  line "raw2"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "+200");
               ("retryAfterMs", Json.Number "+200") ])));
  line "raw3"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number " 200");
               ("retryAfterMs", Json.Number " 200") ])));
  line "raw4"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "200 ");
               ("retryAfterMs", Json.Number "200 ") ])));
  line "raw5"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "2_00");
               ("retryAfterMs", Json.Number "2_00") ])));
  line "raw6"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "_200");
               ("retryAfterMs", Json.Number "_200") ])));
  line "raw7"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "200_");
               ("retryAfterMs", Json.Number "200_") ])));
  line "raw8"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "0xC8");
               ("retryAfterMs", Json.Number "0xC8") ])));
  line "raw9"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "0x1.9p7");
               ("retryAfterMs", Json.Number "0x1.9p7") ])));
  line "raw10"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "0x10");
               ("retryAfterMs", Json.Number "0x10") ])));
  line "raw11"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "1e2");
               ("retryAfterMs", Json.Number "1e2") ])));
  line "raw12"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "2.0e2");
               ("retryAfterMs", Json.Number "2.0e2") ])));
  line "raw13"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number ".5e3");
               ("retryAfterMs", Json.Number ".5e3") ])));
  line "raw14"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "5.e2");
               ("retryAfterMs", Json.Number "5.e2") ])));
  line "raw15"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "inf");
               ("retryAfterMs", Json.Number "inf") ])));
  line "raw16"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "-inf");
               ("retryAfterMs", Json.Number "-inf") ])));
  line "raw17"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "Infinity");
               ("retryAfterMs", Json.Number "Infinity") ])));
  line "raw18"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "nan");
               ("retryAfterMs", Json.Number "nan") ])));
  line "raw19"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "nan(x)");
               ("retryAfterMs", Json.Number "nan(x)") ])));
  line "raw20"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "1e+-2");
               ("retryAfterMs", Json.Number "1e+-2") ])));
  line "raw21"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "1e-+2");
               ("retryAfterMs", Json.Number "1e-+2") ])));
  line "raw22"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "200.00000000000001");
               ("retryAfterMs", Json.Number "200.00000000000001") ])));
  line "raw23"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "9007199254740991");
               ("retryAfterMs", Json.Number "9007199254740991") ])));
  line "raw24"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "9007199254740992");
               ("retryAfterMs", Json.Number "9007199254740992") ])));
  line "raw25"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "9007199254740993");
               ("retryAfterMs", Json.Number "9007199254740993") ])));
  line "raw26"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "-0");
               ("retryAfterMs", Json.Number "-0") ])));
  line "raw27"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "0");
               ("retryAfterMs", Json.Number "0") ])));
  line "raw28"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "599.0");
               ("retryAfterMs", Json.Number "599.0") ])));
  line "raw29"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "1_0_0");
               ("retryAfterMs", Json.Number "1_0_0") ])));
  line "raw30"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "0b11001000");
               ("retryAfterMs", Json.Number "0b11001000") ])));
  line "raw31"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "0o310");
               ("retryAfterMs", Json.Number "0o310") ])));
  line "raw32"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "2e999");
               ("retryAfterMs", Json.Number "2e999") ])));
  line "raw33"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "1e-999");
               ("retryAfterMs", Json.Number "1e-999") ])));
  line "raw34"
    (res_json
       (session_error_decode
          (Json.Object
             [ ("type", Json.String "E"); ("message", Json.String "m");
               ("status", Json.Number "");
               ("retryAfterMs", Json.Number "") ])));
