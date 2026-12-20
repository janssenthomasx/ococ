(* Differential oracle for agent: runs the real
   lib/agent.ml (oracle_src/agent.ml) with real
   json/model_ref/global_paths/config_discovery/
   project_id/config/instructions/config_load and
   verbatim extracts of permission/tool_edit/reference/
   provider_bedrock. Builds a fixed filesystem fixture
   under /tmp/ae5-agent-oracle for documents_of_directory
   and dumps every public surface case for case; the SLA
   harness mirrors it over the host table. *)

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
          Buffer.add_string buf
            (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let raw label value = Printf.printf "%s=%s\n" label value
let bool_s b = if b then "1" else "0"
let opt_s = function Some s -> esc s | None -> "-"
let opt_i = function Some n -> string_of_int n | None -> "-"
let opt_b = function Some b -> bool_s b | None -> "-"

let effect_s = function
  | Permission.Allow -> "allow"
  | Permission.Deny -> "deny"
  | Permission.Ask -> "ask"

let rule_s (r : Permission.rule) =
  esc r.action ^ ":" ^ esc r.resource ^ ":" ^ effect_s r.effect

let rules_s rules = String.concat ";" (List.map rule_s rules)

let model_s = function
  | Some (m : Model_ref.t) ->
      esc m.provider_id ^ "/" ^ esc m.model_id ^ "#"
      ^ opt_s m.variant
  | None -> "-"

let instr_s = function
  | None -> "-"
  | Some (Agent.Text text) -> "text:" ^ esc text
  | Some (Agent.Selected_unselected { selected; unselected }) ->
      "sel:" ^ esc selected ^ "|unsel:" ^ esc unselected

let info_s (a : Agent.info) =
  String.concat "|"
    [
      esc a.id;
      esc a.name;
      model_s a.model;
      Agent.mode_to_string a.mode;
      bool_s a.hidden;
      opt_s a.description;
      opt_s a.system;
      instr_s a.instructions;
      opt_s a.color;
      opt_i a.steps;
      esc (Json.to_string a.request.settings);
      String.concat ";"
        (List.map (fun (k, v) -> esc k ^ ":" ^ esc v) a.request.headers);
      esc (Json.to_string a.request.body);
      rules_s a.permissions;
    ]

let info_opt_s = function Some a -> info_s a | None -> "-"

let registry_s (r : Agent.registry) =
  "default=" ^ opt_s r.default ^ " agents=["
  ^ String.concat ";;" (List.map info_s r.agents)
  ^ "]"

let cfg_rule_s (r : Config.permission_rule) =
  esc r.action ^ ":" ^ esc r.resource ^ ":"
  ^ (match r.effect with
     | Config.Allow -> "allow"
     | Config.Deny -> "deny"
     | Config.Ask -> "ask")

let cfg_agent_s (a : Config.agent) =
  String.concat "|"
    [
      model_s a.model;
      (match a.request with
       | Some raw -> esc (Json.to_string raw)
       | None -> "-");
      opt_s a.system;
      opt_s a.description;
      opt_s a.mode;
      opt_b a.hidden;
      opt_s a.color;
      opt_i a.steps;
      opt_b a.disabled;
      (match a.permissions with
       | Some rules -> String.concat ";" (List.map cfg_rule_s rules)
       | None -> "-");
    ]

let cfg_info_s (c : Config.t) =
  "default_agent=" ^ opt_s c.default_agent ^ " permissions="
  ^ (match c.permissions with
     | Some rules -> String.concat ";" (List.map cfg_rule_s rules)
     | None -> "-")
  ^ " agents="
  ^ (match c.agents with
     | Some agents ->
         String.concat ";;"
           (List.map
              (fun (name, a) -> esc name ^ "=" ^ cfg_agent_s a)
              agents)
     | None -> "-")

let float_bits_s = function
  | Some f ->
      if Float.is_nan f then "nan"
      else Printf.sprintf "%Lx" (Int64.bits_of_float f)
  | None -> "-"

let json_s j = esc (Json.to_string j)

let fields_s fields =
  String.concat ";"
    (List.map (fun (k, v) -> esc k ^ "=" ^ json_s v) fields)

let mk_info id mode hidden =
  { (Agent.default_info id) with mode; hidden }

let cfg_agent ?model ?request ?system ?description ?mode ?hidden ?color
    ?steps ?disabled ?permissions () : Config.agent =
  {
    model;
    request;
    system;
    description;
    mode;
    hidden;
    color;
    steps;
    disabled;
    permissions;
  }

let cfg_doc ?default_agent ?permissions ?agents () : Config.t =
  { Config.empty with default_agent; permissions; agents }

let prule action resource effect : Config.permission_rule =
  { action; resource; effect }

let () =
  (* mode / defaults *)
  List.iter
    (fun m -> line "mode_to_string" (Agent.mode_to_string m))
    [ Agent.Subagent; Agent.Primary; Agent.All ];
  List.iter
    (fun s ->
      line ("mode_of_string:" ^ s)
        (match Agent.mode_of_string s with
         | Some m -> Agent.mode_to_string m
         | None -> "-"))
    [ "subagent"; "primary"; "all"; ""; "Primary"; "all "; "sub" ];
  line "default_id" Agent.default_id;
  raw "default_permissions" (rules_s Agent.default_permissions);
  raw "default_info" (info_s (Agent.default_info "custom"));
  raw "default_info_empty" (info_s (Agent.default_info ""));
  raw "empty_request_settings"
    (json_s Agent.empty_request.settings);
  raw "empty_request_body" (json_s Agent.empty_request.body);
  raw "empty_request_headers"
    (string_of_int (List.length Agent.empty_request.headers));
  raw "rule" (rule_s (Agent.rule "edit" "~/x" Permission.Ask));

  (* temperature *)
  let temp_case label settings body =
    let agent =
      {
        (Agent.default_info "t") with
        request = { settings; headers = []; body };
      }
    in
    raw label (float_bits_s (Agent.temperature agent))
  in
  temp_case "temp_body" (Json.Object [])
    (Json.Object [ ("temperature", Json.Number "0.7") ]);
  temp_case "temp_settings"
    (Json.Object [ ("temperature", Json.Number "1.25") ])
    (Json.Object []);
  temp_case "temp_body_wins"
    (Json.Object [ ("temperature", Json.Number "9") ])
    (Json.Object [ ("temperature", Json.Number "2") ]);
  temp_case "temp_body_string"
    (Json.Object [ ("temperature", Json.Number "3.5") ])
    (Json.Object [ ("temperature", Json.String "0.7") ]);
  temp_case "temp_none" (Json.Object []) (Json.Object []);
  temp_case "temp_body_bad_raw"
    (Json.Object [ ("temperature", Json.Number "4") ])
    (Json.Object [ ("temperature", Json.Number "abc") ]);
  temp_case "temp_exp" (Json.Object [])
    (Json.Object [ ("temperature", Json.Number "1e2") ]);
  temp_case "temp_neg_zero" (Json.Object [])
    (Json.Object [ ("temperature", Json.Number "-0") ]);
  temp_case "temp_inf" (Json.Object [])
    (Json.Object [ ("temperature", Json.Number "inf") ]);
  temp_case "temp_non_object" (Json.Number "5") (Json.String "x");
  temp_case "temp_dup_body" (Json.Object [])
    (Json.Object
       [ ("temperature", Json.Number "1"); ("temperature", Json.Number "2") ]);

  (* prompts / plan *)
  line "prompt_explore" Agent.prompt_explore;
  line "prompt_title" Agent.prompt_title;
  line "prompt_summary" Agent.prompt_summary;
  List.iter
    (fun home ->
      line ("plan_directory:" ^ home) (Agent.plan_directory ~home);
      line ("plan_selected:" ^ home) (Agent.plan_selected ~home))
    [ "/home/u"; ""; "/"; "rel/dir" ];
  line "plan_unselected" Agent.plan_unselected;

  (* builtins *)
  let dump_builtins label home full =
    List.iteri
      (fun i a -> raw (label ^ string_of_int i) (info_s a))
      (Agent.builtins ~home ~full_codemode:full ())
  in
  dump_builtins "builtin_" "/home/u" false;
  dump_builtins "builtin_full_" "/home/u" true;
  dump_builtins "builtin_empty_home_" "" false;

  (* registry / selection *)
  let reg_empty = Agent.registry_of [] in
  raw "reg_empty" (registry_s reg_empty);
  raw "reg_empty_list"
    (String.concat ";;" (List.map info_s (Agent.list reg_empty)));
  raw "reg_empty_selected" (info_opt_s (Agent.selected_default reg_empty));
  raw "reg_empty_resolve_none" (info_opt_s (Agent.resolve reg_empty None));
  raw "reg_empty_resolve_some"
    (info_opt_s (Agent.resolve reg_empty (Some "build")));
  let sel = Agent.select reg_empty None in
  raw "reg_empty_select" (esc sel.id ^ "|" ^ info_opt_s sel.info);
  let sel = Agent.select reg_empty (Some "ghost") in
  raw "reg_empty_select_some" (esc sel.id ^ "|" ^ info_opt_s sel.info);

  let builtins_reg =
    Agent.registry_of (Agent.builtins ~home:"/home/u" ())
  in
  raw "reg_builtins_list_ids"
    (String.concat ","
       (List.map (fun (a : Agent.info) -> a.id) (Agent.list builtins_reg)));
  raw "reg_builtins_selected"
    (info_opt_s (Agent.selected_default builtins_reg));
  raw "reg_get_plan" (info_opt_s (Agent.get builtins_reg "plan"));
  raw "reg_get_missing" (info_opt_s (Agent.get builtins_reg "nope"));
  raw "reg_selectable_subagent"
    (info_opt_s (Agent.selectable (Agent.get builtins_reg "general")));
  raw "reg_selectable_hidden"
    (info_opt_s (Agent.selectable (Agent.get builtins_reg "title")));
  raw "reg_selectable_none" (info_opt_s (Agent.selectable None));
  raw "reg_selectable_all"
    (info_opt_s
       (Agent.selectable (Some (mk_info "any" Agent.All false))));

  let custom =
    Agent.registry_of
      [
        mk_info "first" Agent.Primary false;
        mk_info "build" Agent.Subagent false;
        mk_info "second" Agent.All false;
        mk_info "ghost" Agent.Primary true;
      ]
  in
  raw "reg_custom_selected" (info_opt_s (Agent.selected_default custom));
  raw "reg_custom_list_ids"
    (String.concat ","
       (List.map (fun (a : Agent.info) -> a.id) (Agent.list custom)));
  let with_default d = Agent.set_default custom d in
  List.iter
    (fun d ->
      raw
        ("reg_default_" ^ Option.value d ~default:"none")
        (info_opt_s (Agent.selected_default (with_default d))))
    [ Some "second"; Some "build"; Some "ghost"; Some "missing"; None ];
  let dup =
    Agent.registry_of
      [
        { (mk_info "dup" Agent.Primary false) with name = "One" };
        { (mk_info "dup" Agent.Primary false) with name = "Two" };
        mk_info "other" Agent.Primary false;
      ]
  in
  raw "reg_dup_get" (info_opt_s (Agent.get dup "dup"));
  raw "reg_dup_list_ids"
    (String.concat ","
       (List.map
          (fun (a : Agent.info) -> a.id ^ "/" ^ a.name)
          (Agent.list dup)));
  let only_sub =
    Agent.registry_of
      [ mk_info "a" Agent.Subagent false; mk_info "b" Agent.Primary true ]
  in
  raw "reg_only_sub_selected"
    (info_opt_s (Agent.selected_default only_sub));
  raw "reg_only_sub_list_ids"
    (String.concat ","
       (List.map (fun (a : Agent.info) -> a.id) (Agent.list only_sub)));
  let sel = Agent.select only_sub None in
  raw "reg_only_sub_select" (esc sel.id ^ "|" ^ info_opt_s sel.info);

  (* update / remove / set_default *)
  let base =
    Agent.registry_of
      [ mk_info "a" Agent.Primary false; mk_info "b" Agent.All false ]
  in
  raw "update_name"
    (registry_s
       (Agent.update base "a" (fun a -> { a with name = "Renamed" })));
  raw "update_unknown"
    (registry_s
       (Agent.update base "new" (fun a -> { a with name = "Fresh" })));
  raw "update_id_forced"
    (registry_s
       (Agent.update base "a" (fun a -> { a with id = "hijack" })));
  raw "update_dup"
    (registry_s
       (Agent.update dup "dup" (fun a -> { a with name = "Both" })));
  raw "update_fields"
    (registry_s
       (Agent.update base "b" (fun a ->
            {
              a with
              description = Some "desc";
              hidden = true;
              mode = Agent.Subagent;
              steps = Some 7;
              system = Some "sys";
              permissions = [];
            })));
  raw "update_append_rule"
    (registry_s
       (Agent.update base "a" (fun a ->
            {
              a with
              permissions =
                a.permissions @ [ Agent.rule "shell" "*" Permission.Deny ];
            })));
  raw "update_name_append"
    (registry_s
       (Agent.update base "a" (fun a -> { a with name = a.name ^ "!" })));
  raw "remove_existing" (registry_s (Agent.remove base "a"));
  raw "remove_missing" (registry_s (Agent.remove base "zz"));
  raw "remove_dup" (registry_s (Agent.remove dup "dup"));
  raw "set_default_some" (registry_s (Agent.set_default base (Some "b")));
  raw "set_default_none"
    (registry_s
       (Agent.set_default (Agent.set_default base (Some "b")) None));

  (* permission_of_config / merge_json_object / apply_request *)
  List.iter
    (fun e ->
      raw "permission_of_config"
        (rule_s
           (Agent.permission_of_config (prule "read" "~/x" e))))
    [ Config.Allow; Config.Deny; Config.Ask ];
  let merge_case label base overlay =
    raw label (json_s (Agent.merge_json_object base overlay))
  in
  merge_case "merge_obj"
    (Json.Object [ ("a", Json.Number "1"); ("b", Json.Number "2") ])
    (Json.Object [ ("b", Json.Number "3"); ("c", Json.Number "4") ]);
  merge_case "merge_dup_overlay"
    (Json.Object [ ("a", Json.Number "1") ])
    (Json.Object [ ("a", Json.Number "2"); ("a", Json.Number "3") ]);
  merge_case "merge_dup_base"
    (Json.Object [ ("a", Json.Number "1"); ("a", Json.Number "9") ])
    (Json.Object [ ("b", Json.Number "2") ]);
  merge_case "merge_base_nonobj" (Json.String "x")
    (Json.Object [ ("a", Json.Number "1") ]);
  merge_case "merge_overlay_nonobj"
    (Json.Object [ ("a", Json.Number "1") ])
    (Json.String "x");
  merge_case "merge_both_nonobj" (Json.Number "1") (Json.Bool true);
  merge_case "merge_empty" (Json.Object []) (Json.Object []);

  let req_agent =
    {
      (Agent.default_info "r") with
      request =
        {
          settings = Json.Object [ ("temperature", Json.Number "0.5") ];
          headers = [ ("X-One", "1"); ("X-Two", "2") ];
          body = Json.Object [ ("keep", Json.Bool true) ];
        };
    }
  in
  let apply_req label raw_json =
    raw label (info_s (Agent.apply_request req_agent raw_json))
  in
  apply_req "apply_req_headers"
    (Json.Object
       [
         ( "headers",
           Json.Object
             [
               ("X-Two", Json.String "22");
               ("X-Three", Json.String "3");
               ("X-Num", Json.Number "4");
             ] );
       ]);
  apply_req "apply_req_headers_dup"
    (Json.Object
       [
         ( "headers",
           Json.Object
             [ ("X-One", Json.String "a"); ("X-One", Json.String "b") ] );
       ]);
  apply_req "apply_req_headers_nonobj"
    (Json.Object [ ("headers", Json.String "no") ]);
  apply_req "apply_req_body"
    (Json.Object
       [
         ( "body",
           Json.Object
             [ ("keep", Json.Bool false); ("extra", Json.String "e") ] );
         ("settings", Json.Object [ ("temperature", Json.Number "9") ]);
       ]);
  apply_req "apply_req_body_nonobj"
    (Json.Object [ ("body", Json.String "no") ]);
  apply_req "apply_req_raw_nonobj" (Json.String "no");
  apply_req "apply_req_empty" (Json.Object []);

  (* apply_documents *)
  let home = "/home/u" in
  raw "apply_no_docs"
    (registry_s (Agent.apply_documents ~home builtins_reg []));
  raw "apply_empty_doc"
    (registry_s
       (Agent.apply_documents ~home builtins_reg [ cfg_doc () ]));
  let doc1 =
    cfg_doc ~default_agent:"plan"
      ~permissions:
        [
          prule "read" "~/docs/**" Config.Allow;
          prule "edit" "$HOME/work/*" Config.Ask;
          prule "shell" "~/bin" Config.Deny;
          prule "external_directory" "~" Config.Allow;
        ]
      ~agents:
        [
          ( "build",
            cfg_agent
              ~model:
                { Model_ref.provider_id = "prov"; model_id = "m1"; variant = Some "fast" }
              ~request:
                (Json.Object
                   [
                     ("headers", Json.Object [ ("X-A", Json.String "1") ]);
                     ("body", Json.Object [ ("temperature", Json.Number "0.2") ]);
                   ])
              ~system:"custom system" ~description:"custom desc"
              ~mode:"all" ~hidden:true ~color:"#123abc" ~steps:5
              ~permissions:[ prule "read" "~/secret" Config.Deny ]
              () );
          ("general", cfg_agent ~disabled:true ());
          ("fresh", cfg_agent ~description:"brand new" ~mode:"subagent" ());
          ("plan", cfg_agent ~mode:"bogus" ~disabled:false ());
        ]
      ()
  in
  raw "apply_doc1"
    (registry_s (Agent.apply_documents ~home builtins_reg [ doc1 ]));
  raw "apply_config_doc1"
    (registry_s (Agent.apply_config ~home builtins_reg doc1));
  let doc_a =
    cfg_doc ~default_agent:"general"
      ~permissions:[ prule "read" "~/a" Config.Allow ]
      ~agents:[ ("temp", cfg_agent ~description:"v1" ()) ]
      ()
  in
  let doc_b =
    cfg_doc
      ~permissions:[ prule "edit" "~/b" Config.Deny ]
      ~agents:
        [
          ("temp", cfg_agent ~disabled:true ());
          ("later", cfg_agent ());
        ]
      ()
  in
  let doc_c =
    cfg_doc ~default_agent:"later"
      ~agents:[ ("temp", cfg_agent ~description:"v2" ()) ]
      ()
  in
  raw "apply_multi"
    (registry_s
       (Agent.apply_documents ~home builtins_reg [ doc_a; doc_b; doc_c ]));
  raw "apply_windows_home"
    (registry_s
       (Agent.apply_documents ~home:"C:\\Users\\u"
          (Agent.registry_of [ mk_info "a" Agent.Primary false ])
          [
            cfg_doc
              ~permissions:
                [
                  prule "read" "~/docs" Config.Allow;
                  prule "read" "$HOME\\work" Config.Ask;
                  prule "read" "~" Config.Deny;
                ]
              ();
          ]));
  raw "apply_relative_home"
    (registry_s
       (Agent.apply_documents ~home:"relhome"
          (Agent.registry_of [ mk_info "a" Agent.Primary false ])
          [
            cfg_doc
              ~permissions:[ prule "edit" "~/x/../y" Config.Allow ]
              ();
          ]));

  (* instruction sections / system parts *)
  raw "section_order"
    (String.concat "," Agent.instruction_section_order);
  let parts_case label default agent initial =
    raw label
      (String.concat ";;"
         (List.map esc
            (Agent.system_parts ~default_prompt:default agent
               ~initial_instructions:initial)))
  in
  let plain = Agent.default_info "p" in
  let with_system = { plain with system = Some "agent sys" } in
  let empty_system = { plain with system = Some "" } in
  parts_case "parts_default" "default sys" plain [ "one"; "two" ];
  parts_case "parts_agent_system" "default sys" with_system [ "one" ];
  parts_case "parts_empty_system" "default sys" empty_system [];
  parts_case "parts_empty_default" "" plain [];
  parts_case "parts_empty_initial" "d" plain [ "" ];
  parts_case "parts_mixed_initial" "d" plain [ "a"; ""; "b" ];

  (* instruction texts / rendering *)
  let text_agent =
    {
      (Agent.default_info "writer") with
      name = "Writer";
      instructions = Some (Agent.Text "Write well.");
    }
  in
  let sel_agent =
    {
      (Agent.default_info "plan") with
      name = "Plan";
      instructions =
        Some
          (Agent.Selected_unselected
             { selected = "SEL"; unselected = "UNSEL" });
    }
  in
  let texts_s = function
    | None -> "-"
    | Some (t : Agent.instruction_texts) ->
        esc t.agent_id ^ "|" ^ esc t.active ^ "|" ^ esc t.inactive
        ^ "|" ^ esc t.changed
  in
  raw "texts_none" (texts_s (Agent.instruction_texts plain));
  raw "texts_text" (texts_s (Agent.instruction_texts text_agent));
  raw "texts_selected" (texts_s (Agent.instruction_texts sel_agent));
  let t_text = Agent.instruction_texts text_agent in
  let t_sel = Agent.instruction_texts sel_agent in
  let t_text2 =
    Agent.instruction_texts
      { text_agent with instructions = Some (Agent.Text "Write better.") }
  in
  let render label previous current =
    raw label
      (opt_s
         (Agent.render_instruction_change ~previous ~current))
  in
  render "render_none_none" None None;
  render "render_none_some" None t_text;
  render "render_some_none" t_text None;
  render "render_switch" t_text t_sel;
  render "render_switch_back" t_sel t_text;
  render "render_same" t_text t_text;
  render "render_changed" t_text t_text2;
  (match t_text with
   | Some t ->
       raw "render_removed_same"
         (opt_s (Agent.render_instruction_removed ~selected_id:"writer" t));
       raw "render_removed_other"
         (opt_s (Agent.render_instruction_removed ~selected_id:"plan" t))
   | None -> ());

  (* Markdown agent files *)
  raw "native_keys" (String.concat "," Agent.agent_native_keys);
  raw "known_keys" (String.concat "," Agent.agent_known_keys);
  let md_case label directory filepath primary content =
    let result =
      try
        match
          Agent.parse_agent_markdown ~directory ~filepath ~primary content
        with
        | Some (name, agent) -> esc name ^ "=" ^ cfg_agent_s agent
        | None -> "-"
      with Failure message -> "raised:" ^ esc message
    in
    raw label result
  in
  let dir = "/cfg" in
  md_case "md_empty" dir "/cfg/agent/x.md" false "";
  md_case "md_no_frontmatter" dir "/cfg/agent/plain.md" false
    "Just a body.\nSecond line.\n";
  md_case "md_unclosed" dir "/cfg/agent/x.md" false
    "---\nname: x\nbody without close\n";
  md_case "md_native_full" dir "/cfg/agent/reviewer.md" false
    "---\nname: reviewer\ndescription: Reviews code\nmode: subagent\n\
     hidden: true\ncolor: \"#a1b2c3\"\nsteps: 12\nmodel: prov/model-x\n\
     variant: fast\npermissions:\n  - action: read\n    resource: \"~/docs\"\n    effect: allow\n  - action: edit\n    resource: \"*\"\n    effect: deny\n---\nYou review code.\n";
  md_case "md_native_request" dir "/cfg/agents/req.md" false
    "---\nrequest:\n  headers:\n    X-Key: value\n  body:\n    temperature: 0.3\n    nested:\n      a: 1\nsystem: ignored frontmatter\n---\nBody system.\n";
  md_case "md_native_disabled" dir "/cfg/agent/off.md" false
    "---\ndisabled: true\ndescription: turned off\n---\nBody.\n";
  md_case "md_primary" dir "/cfg/mode/focus.md" true
    "---\ndescription: focus mode\n---\nFocus.\n";
  md_case "md_primary_overrides_mode" dir "/cfg/mode/focus.md" true
    "---\nmode: subagent\n---\nFocus.\n";
  md_case "md_name_from_path" dir "/cfg/agents/deep/nested.md" false
    "---\ndescription: nested\n---\nBody.\n";
  md_case "md_name_mode_path" dir "/cfg/modes/plan2.md" true
    "Body only.\n";
  md_case "md_name_no_prefix" dir "/elsewhere/agent/x.md" false
    "Body.\n";
  md_case "md_name_dir_equal" "/cfg/agent" "/cfg/agent" false "Body.\n";
  md_case "md_name_no_slash_rest" "/cfg" "/cfgagent/x.md" false "Body.\n";
  md_case "md_name_non_string" dir "/cfg/agent/typed.md" false
    "---\nname: 42\ndescription: typed\n---\nBody.\n";
  md_case "md_name_empty" dir "/cfg/agent/empty.md" false
    "---\nname: \"\"\ndescription: empty name\n---\nBody.\n";
  md_case "md_name_dot_md" dir "/cfg/agent/.md" false "Body.\n";
  md_case "md_name_double_md" dir "/cfg/agent/x.md.md" false "Body.\n";
  md_case "md_model_variant_join" dir "/cfg/agent/mv.md" false
    "---\nmodel: prov/m\nvariant: v1\ndescription: d\n---\nBody.\n";
  md_case "md_model_variant_hash" dir "/cfg/agent/mv.md" false
    "---\nmodel: prov/m#old\nvariant: v1\ndescription: d\n---\nBody.\n";
  md_case "md_variant_empty" dir "/cfg/agent/mv.md" false
    "---\nmodel: prov/m\nvariant: \"\"\ndescription: d\n---\nBody.\n";
  md_case "md_variant_hash" dir "/cfg/agent/mv.md" false
    "---\nmodel: prov/m\nvariant: \"a#b\"\ndescription: d\n---\nBody.\n";
  md_case "md_legacy_basic" dir "/cfg/agent/old.md" false
    "---\ndescription: legacy\ntemperature: 0.9\ntop_p: 0.5\n\
     prompt: ignored prompt\n---\nLegacy body.\n";
  md_case "md_legacy_tools" dir "/cfg/agent/tools.md" false
    "---\ntools:\n  write: true\n  patch: false\n  bash: true\n  task: false\n  apply_patch: true\n  experimental_image_generate: true\n  read: true\n---\nBody.\n";
  md_case "md_legacy_permission_string" dir "/cfg/agent/perm.md" false
    "---\npermission: ask\ncustom_key: 1\n---\nBody.\n";
  md_case "md_legacy_permission_map" dir "/cfg/agent/perm.md" false
    "---\npermission:\n  edit:\n    \"~/work/*\": allow\n    \"*\": deny\n  bash: ask\n  bogus: maybe\n---\nBody.\n";
  md_case "md_legacy_options" dir "/cfg/agent/opts.md" false
    "---\noptions:\n  seed: 7\n  shared: from-options\nshared: from-entry\ncustom_list:\n  - 1\n  - two\n  - true\ncustom_map:\n  nested: yes\n---\nBody.\n";
  md_case "md_legacy_disable_maxsteps" dir "/cfg/agent/old2.md" false
    "---\ndisable: true\nmaxSteps: 9\ncolor: red\nunknown: x\n---\nBody.\n";
  md_case "md_legacy_model_variant" dir "/cfg/agent/old3.md" false
    "---\nmodel: azure-cognitive-services/gpt\nvariant: turbo\nunknown: x\n---\nBody.\n";
  md_case "md_legacy_model_invalid" dir "/cfg/agent/old4.md" false
    "---\nmodel: not-a-ref\nvariant: turbo\nunknown: x\n---\nBody.\n";
  md_case "md_legacy_request_body" dir "/cfg/agent/old5.md" false
    "---\nrequest:\n  body:\n    existing: 1\n    temperature: 0.1\ntemperature: 0.8\ncustom: c\n---\nBody.\n";
  md_case "md_native_strips_legacy_keys" dir "/cfg/agent/strip.md" false
    "---\ntemperature: 0.5\ntools:\n  read: true\nname: strip\nvariant: v\ndescription: d\n---\nBody.\n";
  md_case "md_unsupported_plus_native" dir "/cfg/agent/mix.md" false
    "---\nunknown_key: 1\nsystem: native\ntemperature: 0.5\n---\nBody.\n";
  md_case "md_invalid_steps_zero" dir "/cfg/agent/s.md" false
    "---\nsteps: 0\n---\nBody.\n";
  md_case "md_invalid_steps_float" dir "/cfg/agent/s.md" false
    "---\nsteps: 1.5\n---\nBody.\n";
  md_case "md_steps_float_int" dir "/cfg/agent/s.md" false
    "---\nsteps: 3.0\n---\nBody.\n";
  md_case "md_invalid_mode" dir "/cfg/agent/s.md" false
    "---\nmode: bogus\n---\nBody.\n";
  md_case "md_invalid_hidden" dir "/cfg/agent/s.md" false
    "---\nhidden: \"yes\"\n---\nBody.\n";
  md_case "md_invalid_description" dir "/cfg/agent/s.md" false
    "---\ndescription: 42\n---\nBody.\n";
  md_case "md_invalid_color_kept" dir "/cfg/agent/s.md" false
    "---\ncolor: blue\ndescription: d\n---\nBody.\n";
  md_case "md_invalid_permissions" dir "/cfg/agent/s.md" false
    "---\npermissions:\n  - action: read\n    effect: allow\n---\nBody.\n";
  md_case "md_permissions_extra_keys" dir "/cfg/agent/s.md" false
    "---\npermissions:\n  - action: experimental_image_generate\n    resource: \"*\"\n    effect: ask\n    extra: drop\n---\nBody.\n";
  md_case "md_invalid_request" dir "/cfg/agent/s.md" false
    "---\nrequest: nope\n---\nBody.\n";
  md_case "md_invalid_request_headers" dir "/cfg/agent/s.md" false
    "---\nrequest:\n  headers:\n    X-Num: 4\n---\nBody.\n";
  md_case "md_invalid_request_body" dir "/cfg/agent/s.md" false
    "---\nrequest:\n  body: nope\n---\nBody.\n";
  md_case "md_request_extra_keys" dir "/cfg/agent/s.md" false
    "---\nrequest:\n  settings:\n    a: 1\n  body:\n    b: 2\n---\nBody.\n";
  md_case "md_model_object" dir "/cfg/agent/s.md" false
    "---\nmodel:\n  providerID: prov\n  model: m1\n  variant: v\n---\nBody.\n";
  md_case "md_model_object_modelid" dir "/cfg/agent/s.md" false
    "---\nmodel:\n  providerID: prov\n  modelID: m1\n---\nBody.\n";
  md_case "md_model_string_noslash" dir "/cfg/agent/s.md" false
    "---\nmodel: noslash\ndescription: d\n---\nBody.\n";
  md_case "md_model_string_bad_variant" dir "/cfg/agent/s.md" false
    "---\nmodel: prov/m#a#b\ndescription: d\n---\nBody.\n";
  md_case "md_body_trim" dir "/cfg/agent/s.md" false
    "---\ndescription: d\n---\n\n\n  Padded body.  \n\n";
  md_case "md_body_empty" dir "/cfg/agent/s.md" false
    "---\ndescription: d\n---\n";
  md_case "md_legacy_numeric_keys" dir "/cfg/agent/num.md" false
    "---\ntools:\n  \"2\": true\n  \"10\": false\n  read: true\npermission:\n  \"1\": ask\n---\nBody.\n";
  md_case "md_sexagesimal_raise" dir "/cfg/agent/s.md" false
    "---\nvalue: 1:2.3.4\n---\nBody.\n";

  (* legacy_agent_options *)
  let legacy_opts label entries =
    raw label (fields_s (Agent.legacy_agent_options entries))
  in
  legacy_opts "legacy_opts_basic"
    [
      ("name", Json.String "x");
      ("temperature", Json.Number "0.5");
      ("custom", Json.Number "1");
      ("options", Json.Object [ ("seed", Json.Number "7"); ("custom", Json.Number "0") ]);
      ("other", Json.String "y");
    ];
  legacy_opts "legacy_opts_no_options"
    [ ("model", Json.String "p/m"); ("extra", Json.Bool true) ];
  legacy_opts "legacy_opts_options_nonobj"
    [ ("options", Json.String "no"); ("extra", Json.Null) ];
  legacy_opts "legacy_opts_dup"
    [
      ("dup", Json.Number "1");
      ("dup", Json.Number "2");
      ("options", Json.Object [ ("dup", Json.Number "0") ]);
    ];
  legacy_opts "legacy_opts_empty" [];

  (* documents_of_directory fixture *)
  let root = "/tmp/ae5-agent-oracle" in
  let sh cmd = ignore (Sys.command cmd) in
  sh ("rm -rf " ^ root);
  let write path content =
    sh ("mkdir -p " ^ Filename.dirname path);
    let channel = open_out_bin path in
    output_string channel content;
    close_out channel
  in
  let cfg = root ^ "/cfg" in
  write (cfg ^ "/agent/alpha.md")
    "---\ndescription: alpha\n---\nAlpha body.\n";
  write (cfg ^ "/agent/sub/beta.md") "Beta body only.\n";
  write (cfg ^ "/agent/sub/deep/gamma.md")
    "---\nname: gamma\ndescription: g\n---\nGamma.\n";
  write (cfg ^ "/agent/node_modules/skip.md") "Skip.\n";
  write (cfg ^ "/agent/.git/skip2.md") "Skip2.\n";
  write (cfg ^ "/agent/readme.txt") "Not markdown.\n";
  write (cfg ^ "/agent/UPPER.MD") "Upper.\n";
  write (cfg ^ "/agent/empty.md") "";
  write (cfg ^ "/agent/broken.md") "---\nsteps: 0\n---\nBroken.\n";
  write (root ^ "/outside/omega.md")
    "---\ndescription: omega\n---\nOmega.\n";
  sh ("ln -s " ^ root ^ "/outside " ^ cfg ^ "/agent/ext");
  sh ("ln -s " ^ cfg ^ "/agent " ^ cfg ^ "/agent/loop");
  sh ("ln -s " ^ cfg ^ "/agent/alpha.md " ^ cfg ^ "/agent/link.md");
  sh ("ln -s " ^ cfg ^ "/agent/nope.md " ^ cfg ^ "/agent/dangling.md");
  sh ("ln -s " ^ cfg ^ "/agent " ^ cfg ^ "/agents");
  write (cfg ^ "/mode/focus.md")
    "---\ndescription: focus\n---\nFocus.\n";
  write (cfg ^ "/mode/sub/deep.md") "Deep mode.\n";
  sh ("mkdir -p " ^ cfg ^ "/mode/dir.md");
  write (cfg ^ "/modes/plan2.md") "Plan2 body.\n";
  write (cfg ^ "/modes/alpha.md")
    "---\ndescription: alpha mode\n---\nAlpha mode.\n";
  let docs_case label directory =
    let result =
      try
        String.concat ";;"
          (List.map cfg_info_s (Agent.documents_of_directory directory))
      with Failure message -> "raised:" ^ esc message
    in
    raw label result
  in
  docs_case "docs_cfg" cfg;
  docs_case "docs_cfg_slash" (cfg ^ "/");
  docs_case "docs_missing" (root ^ "/nope");
  docs_case "docs_outside" (root ^ "/outside")
