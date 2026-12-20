(* Oracle driver for server_seed. argv[1] = work dir (fs fixtures
   and git repos prepared by the runner). *)

let work = Sys.argv.(1)

let jdump j = Json.to_string j

let opt_str = function None -> "-" | Some s -> Printf.sprintf "%S" s

let opt_bool = function None -> "-" | Some b -> string_of_bool b

let cfg ?automations ?policies ?commands ?plugins ?(extra = []) () : Config.t =
  { Config.automations; policies; commands; plugins; extra }

let json_of text =
  match Json.parse text with Ok j -> j | Error _ -> Json.Null

(* --- decode_markdown_command --- *)

let decode_case label name content =
  Printf.printf "== %s\n" label;
  match Server_seed.decode_markdown_command ~name content with
  | None -> Printf.printf "none\n"
  | Some c ->
      Printf.printf "cmd name=%S desc=%s template=%S agent=%s model=%s sub=%s info=%s\n"
        c.Server_seed.name (opt_str c.description) c.template
        (opt_str c.agent) (opt_str c.model) (opt_bool c.subagent)
        (jdump c.info)

let s_decode () =
  decode_case "dec_plain" "greet" "---\ndescription: Say hi\nagent: build\n---\nHello $ARGUMENTS\n";
  decode_case "dec_no_frontmatter" "plain" "Just a body\nline2\n";
  decode_case "dec_unclosed" "unclosed" "---\ndescription: x\nbody without close\n";
  decode_case "dec_empty_fm" "emptyfm" "---\n---\nBody\n";
  decode_case "dec_dots_close" "dots" "---\ndescription: d\n...\nBody\n";
  decode_case "dec_bom" "bom" "\xef\xbb\xbf---\ndescription: bomd\n---\nB\n";
  decode_case "dec_quoted" "q" "---\ndescription: \"quoted: value\"\nagent: 'single ''q'''\n---\nT\n";
  decode_case "dec_bool_variants" "b" "---\nsubagent: yes\n---\nT\n";
  decode_case "dec_bool_off" "b2" "---\nsubagent: Off\n---\nT\n";
  decode_case "dec_subtask_fallback" "st" "---\nsubtask: true\n---\nT\n";
  decode_case "dec_subagent_wins" "sw" "---\nsubagent: false\nsubtask: true\n---\nT\n";
  decode_case "dec_wrong_type" "wt" "---\ndescription: 42\n---\nT\n";
  decode_case "dec_wrong_bool" "wb" "---\nsubagent: maybe\n---\nT\n";
  decode_case "dec_model_variant" "mv" "---\nmodel: openai/gpt-5\nvariant: high\n---\nT\n";
  decode_case "dec_model_hash" "mh" "---\nmodel: openai/gpt-5#low\nvariant: high\n---\nT\n";
  decode_case "dec_variant_empty" "ve" "---\nmodel: m\nvariant: ''\n---\nT\n";
  decode_case "dec_variant_hash" "vh" "---\nmodel: m\nvariant: a#b\n---\nT\n";
  decode_case "dec_template_field" "tf" "---\ntemplate: from fm\ndescription: d\n---\nbody text\n";
  decode_case "dec_flow_list" "fl" "---\ndescription: d\ntags: [a, b, 3]\n---\nT\n";
  decode_case "dec_flow_map" "fm" "---\nmeta: {a: 1, b: [x, y]}\n---\nT\n";
  decode_case "dec_flow_invalid" "fi" "---\ntags: [a, b\n---\nT\n";
  decode_case "dec_flow_trailing" "ft" "---\ndescription: [tag] rest\n---\nT\n";
  decode_case "dec_block_scalar" "bs" "---\ndescription: |\n  line1\n  line2\n---\nT\n";
  decode_case "dec_block_folded" "bf" "---\ndescription: >\n  word1\n  word2\n\n  para2\n---\nT\n";
  decode_case "dec_block_strip" "bst" "---\ndescription: |-\n  x\n---\nT\n";
  decode_case "dec_block_keep" "bk" "---\ndescription: |+\n  x\n\n\n---\nT\n";
  decode_case "dec_nested_map" "nm" "---\nouter:\n  inner: v\n  n: 3\ndescription: d\n---\nT\n";
  decode_case "dec_seq" "sq" "---\nitems:\n  - one\n  - two\n---\nT\n";
  decode_case "dec_seq_maps" "sm" "---\nitems:\n  - name: a\n    v: 1\n  - name: b\n---\nT\n";
  decode_case "dec_anchor" "an" "---\ndescription: &d anchored\nagent: *d\n---\nT\n";
  decode_case "dec_anchor_missing" "am" "---\nagent: *nope\n---\nT\n";
  decode_case "dec_merge_key" "mk" "---\nbase: &b\n  agent: build\n  model: m1\n<<: *b\ndescription: d\n---\nT\n";
  decode_case "dec_duplicate" "dup" "---\ndescription: a\ndescription: b\n---\nT\n";
  decode_case "dec_numbers" "num" "---\na: 0x10\nb: 0o17\nc: 017\nd: 1_000\ne: 1:30\nf: .inf\ng: 1.5e3\nh: 9007199254740993\n---\nT\n";
  decode_case "dec_timestamp" "ts" "---\ndescription: 2024-01-15\nwhen: 2024-01-15 10:30\n---\nT\n";
  decode_case "dec_nulls" "nu" "---\na: ~\nb: null\nc:\n---\nT\n";
  decode_case "dec_tag_str" "tg" "---\ndescription: !!str 42\n---\nT\n";
  decode_case "dec_tag_int" "ti" "---\na: !!int \"42\"\n---\nT\n";
  decode_case "dec_tag_bad" "tb" "---\na: !!int abc\n---\nT\n";
  decode_case "dec_multiline_plain" "mp" "---\ndescription: first\n  second part\n---\nT\n";
  decode_case "dec_multiline_quoted" "mq" "---\ndescription: \"first\n  second\"\n---\nT\n";
  decode_case "dec_explicit_key" "ek" "---\n? description\n: explicit\n---\nT\n";
  decode_case "dec_comment" "cm" "---\n# comment\ndescription: d # trailing\n---\nT\n";
  decode_case "dec_key_colon_nospace" "kc" "---\ndescription:d\n---\nT\n";
  decode_case "dec_body_trim" "bt" "---\ndescription: d\n---\n\n\n  spaced body  \n\n";
  decode_case "dec_not_map" "nmap" "---\n- just\n- a list\n---\nT\n";
  decode_case "dec_scalar_doc" "sd" "---\njust text\n---\nT\n";
  decode_case "dec_metadata" "md" "---\ndescription: d\nmetadata:\n  a: 1\n---\nT\n";
  decode_case "dec_crlf" "crlf" "---\r\ndescription: d\r\n---\r\nBody\r\n";
  decode_case "dec_flow_multiline" "fml" "---\ntags: [a,\n  b]\n---\nT\n";
  decode_case "dec_quoted_key" "qk" "---\n\"description\": quoted key\n---\nT\n";
  decode_case "dec_escape" "esc" "---\ndescription: \"a\\nb\\t\\\"q\\\"\"\n---\nT\n";
  decode_case "dec_bad_escape" "besc" "---\ndescription: \"a\\qb\"\n---\nT\n"

(* --- scan_markdown_commands --- *)

let s_scan () =
  Printf.printf "== scan\n";
  let dir = Filename.concat work "fixdir" in
  let commands = Server_seed.scan_markdown_commands dir in
  List.iter
    (fun (c : Server_seed.markdown_command) ->
      Printf.printf "cmd %S %s %S\n" c.name (opt_str c.description) c.template)
    commands;
  Printf.printf "== scan_missing\n";
  let commands = Server_seed.scan_markdown_commands (Filename.concat work "nope") in
  Printf.printf "count %d\n" (List.length commands)

(* --- evaluate_template --- *)

let shell_log = ref []

let run_shell source =
  shell_log := source :: !shell_log;
  match source with
  | "echo hi" -> Ok "hi"
  | "date" -> Ok "2024-01-01"
  | "fail" -> Error "boom"
  | _ -> Ok ("ran:" ^ source)

let template_case label template input =
  Printf.printf "== %s\n" label;
  shell_log := [];
  (match Server_seed.evaluate_template ~run_shell template input with
   | Ok text -> Printf.printf "ok %S\n" text
   | Error message -> Printf.printf "err %S\n" message);
  List.iter (fun s -> Printf.printf "sh %S\n" s) (List.rev !shell_log)

let s_template () =
  template_case "tpl_plain" "Hello" "";
  template_case "tpl_arguments" "Say $ARGUMENTS please" "hi there";
  template_case "tpl_positional" "$1 and $2" "a b c";
  template_case "tpl_last_rest" "$1 then $2" "a b c d";
  template_case "tpl_missing" "$3" "a b";
  template_case "tpl_append" "Base text" "extra input";
  template_case "tpl_append_empty" "Base" "   ";
  template_case "tpl_quoted_args" "$1|$2" "\"a b\" c";
  template_case "tpl_single_quotes" "$1|$2" "'x y' z";
  template_case "tpl_image" "$1|$2" "[Image 1] rest";
  template_case "tpl_image_lower" "$1" "[image 12]";
  template_case "tpl_dollar_zero" "$0 $1" "a";
  template_case "tpl_dollar_dollar" "$$1" "a";
  template_case "tpl_trailing_dollar" "cost $" "x";
  template_case "tpl_multi_digit" "$10 $2" "a b c d e f g h i j k";
  template_case "tpl_shell" "Today is !`date` ok" "";
  template_case "tpl_shell_two" "!`echo hi` and !`date`" "";
  template_case "tpl_shell_fail" "!`fail` x" "";
  template_case "tpl_shell_unclosed" "!`date" "";
  template_case "tpl_shell_empty" "!``" "";
  template_case "tpl_shell_after_args" "$1 !`echo hi`" "go";
  template_case "tpl_arguments_twice" "$ARGUMENTS / $ARGUMENTS" "x y";
  template_case "tpl_trim" "  padded  " "";
  template_case "tpl_unterminated_quote" "$1|$2" "\"abc def";
  template_case "tpl_mid_word_quote" "$1|$2" "a\"b\" c";
  template_case "tpl_arguments_suffix" "$ARGUMENTSX" "in";
  template_case "tpl_positional_repeat" "$2 $2 $1" "a b"

(* --- commands_with --- *)

let prompt server name description : Mcp.prompt =
  { server; name; title = None; description; arguments = []; raw = Json.Null }

let commands_case label config entries mcp_prompts plugin_commands =
  Printf.printf "== %s\n" label;
  let result =
    Server_seed.commands_with ~plugin_commands ~entries ~mcp_prompts config
  in
  List.iter (fun j -> Printf.printf "c %s\n" (jdump j)) result

let doc ?path info = Config_load.Document { path; info }

let s_commands () =
  commands_case "cmd_default" (cfg ()) [] [] [];
  commands_case "cmd_config" (cfg ~commands:[ ("deploy", json_of {|{"description":"Deploy it"}|}); ("plain", json_of {|{}|}) ] ()) [] [] [];
  commands_case "cmd_goal_off" (cfg ~plugins:[ Json.String "-opencode.goal" ] ()) [] [] [];
  commands_case "cmd_goal_readd" (cfg ~plugins:[ Json.String "-opencode.goal"; Json.String "opencode.goal" ] ()) [] [] [];
  commands_case "cmd_goal_wildcard" (cfg ~plugins:[ Json.String "-opencode.*" ] ()) [] [] [];
  commands_case "cmd_mcp" (cfg ()) [] [ prompt "srv one" "do it" (Some "Does"); prompt "s" "n" None ] [];
  commands_case "cmd_entries"
    (cfg ~commands:[ ("shared", json_of {|{"description":"from config"}|}) ] ())
    [ doc (cfg ~commands:[ ("shared", json_of {|{"description":"from doc"}|}); ("doconly", json_of {|{}|}) ] ());
      Config_load.Directory (Filename.concat work "fixdir");
      Config_load.Wellknown { integration_id = "wk"; info = cfg ~commands:[ ("wkcmd", json_of {|{}|}) ] () };
      Config_load.Integration { integration_id = "i"; organization = None; info = cfg ~commands:[ ("intcmd", json_of {|{}|}) ] () } ]
    [] [ ("plugcmd", Some "plugin one"); ("init", Some "replaced") ];
  commands_case "cmd_desc_nonstr" (cfg ~commands:[ ("x", json_of {|{"description":5}|}) ] ()) [] [] []

(* --- references --- *)

let refs_case label entries =
  Printf.printf "== %s\n" label;
  let result =
    Server_seed.references ~directory:"/work/proj" ~home:"/home/u"
      ~repos:"/repos" entries
  in
  List.iter (fun j -> Printf.printf "r %s\n" (jdump j)) result

let refs_doc path references =
  doc ?path (cfg ~extra:[ ("references", references) ] ())

let s_references () =
  refs_case "ref_local_str" [ refs_doc None (json_of {|{"docs":"./docs"}|}) ];
  refs_case "ref_local_abs" [ refs_doc None (json_of {|{"docs":"/abs/path"}|}) ];
  refs_case "ref_local_tilde" [ refs_doc None (json_of {|{"docs":"~/notes"}|}) ];
  refs_case "ref_local_obj" [ refs_doc None (json_of {|{"docs":{"path":"../up","description":"Up","hidden":true}}|}) ];
  refs_case "ref_git" [ refs_doc None (json_of {|{"lib":"github:owner/repo"}|}) ];
  refs_case "ref_git_branch" [ refs_doc None (json_of {|{"lib":{"repository":"https://github.com/o/r.git","branch":"feat/x"}}|}) ];
  refs_case "ref_git_scp" [ refs_doc None (json_of {|{"lib":"git@gitlab.com:o/r.git"}|}) ];
  refs_case "ref_file_dropped" [ refs_doc None (json_of {|{"lib":"file:///tmp/x"}|}) ];
  refs_case "ref_invalid_alias" [ refs_doc None (json_of {|{"bad name":"./x","ok":"./y","a/b":"./z","":"./e"}|}) ];
  refs_case "ref_doc_path_base" [ refs_doc (Some "/cfg/sub/opencode.json") (json_of {|{"docs":"./docs"}|}) ];
  refs_case "ref_wellknown" [ Config_load.Wellknown { integration_id = "wk"; info = cfg ~extra:[ ("references", json_of {|{"docs":"./docs"}|}) ] () } ];
  refs_case "ref_replace" [ refs_doc None (json_of {|{"a":"./one"}|}); refs_doc None (json_of {|{"a":"./two","b":"./bee"}|}) ];
  refs_case "ref_dotdot" [ refs_doc None (json_of {|{"x":"a/../../b/./c"}|}) ];
  refs_case "ref_nonstring" [ refs_doc None (json_of {|{"n":5,"o":{"other":1},"arr":[1]}|}) ];
  refs_case "ref_no_refs" [ doc (cfg ()) ];
  refs_case "ref_dir_entry" [ Config_load.Directory "/x" ]

(* --- skills / mcp / plugins --- *)

let skill id name description autoinvoke path content : Instructions.skill =
  { id; name; description; autoinvoke; path; content; files = []; origin_server = None }

let s_lists () =
  Printf.printf "== skills\n";
  List.iter
    (fun j -> Printf.printf "s %s\n" (jdump j))
    (Server_seed.skills
       [ skill "a" "Alpha" (Some "first") (Some true) "/p/a.md" "body";
         skill "b" "Beta" None None "/p/b.md" "" ]);
  Printf.printf "== mcp\n";
  List.iter
    (fun j -> Printf.printf "m %s\n" (jdump j))
    (Server_seed.mcp_servers
       [ ({ Mcp.name = "zeta"; status = Mcp.Connected; title = Some "Z" }, None);
         ({ Mcp.name = "alpha"; status = Mcp.Failed "nope"; title = None }, Some "int1");
         ({ Mcp.name = "mid"; status = Mcp.Needs_auth "login"; title = None }, None);
         ({ Mcp.name = "pend"; status = Mcp.Pending; title = None }, None);
         ({ Mcp.name = "dis"; status = Mcp.Disabled; title = None }, None) ]);
  Printf.printf "== plugins\n";
  List.iter
    (fun j -> Printf.printf "p %s\n" (jdump j))
    (Server_seed.plugins
       [ { Plugin.id = Some "a"; source = Plugin.Builtin;
           features = { server = true; tui = false; rpc = true; gui = false };
           state = Plugin.Active };
         { Plugin.id = None; source = Plugin.Sdk;
           features = { server = false; tui = false; rpc = false; gui = false };
           state = Plugin.Failed { error = "bad"; ref_ = Some "r1" } };
         { Plugin.id = Some "loc"; source = Plugin.Local "/x/p.ts";
           features = { server = false; tui = true; rpc = false; gui = false };
           state = Plugin.Failed { error = "e"; ref_ = None } };
         { Plugin.id = Some "pkg";
           source = Plugin.Package { target = "pkg@1"; version = Some "1.0"; outdated = true; updating = true };
           features = { server = true; tui = true; rpc = true; gui = true };
           state = Plugin.Active } ])

(* --- integrations --- *)

let s_integrations () =
  Printf.printf "== integrations\n";
  let field =
    Auth_login.form_field ~key:"apiKey" "string" ~title:"API Key"
      ~description:"Your key" ~required:true ~format:"password"
      ~min_length:3 ~max_length:64 ~pattern:"^sk-" ~placeholder:"sk-..."
      ~default:(Json.String "sk-x")
  in
  let num_field =
    Auth_login.form_field ~key:"temp" "number" ~minimum:0.5 ~maximum:2.0
      ~min_items:1 ~max_items:5 ~hidden:true
      ~when_:[ ("mode", "eq", Json.String "adv") ]
  in
  let choice =
    Auth_login.form_field ~key:"model" "multiselect"
      ~options:[ ("a", "A"); ("b", "B") ]
      ~option_descriptions:[ ("a", "first") ] ~custom:true
  in
  let empty_custom =
    Auth_login.form_field ~key:"free" "string" ~custom:true
  in
  let ext_field =
    Auth_login.form_field ~key:"ext" "external" ~url:"https://x.test"
  in
  let float_field =
    Auth_login.form_field ~key:"ratio" "number" ~minimum:1e15 ~maximum:0.1
  in
  let integrations : Auth_login.integration list =
    [ { id = "prov"; name = "Provider"; metadata_source = Some "models.dev";
        methods =
          [ Auth_login.Key_method { label = Some "Key"; form = Some [ field; num_field ] };
            Auth_login.OAuth_method { id = "oauth"; label = "OAuth"; form = None };
            Auth_login.Command_method { id = "cmd"; label = "Cmd"; command = [ "login"; "--x" ] };
            Auth_login.External_method { id = "ext"; label = "Ext"; form = Some [ ext_field ] };
            Auth_login.Env_method { names = [ "API_KEY"; "OTHER" ] } ];
        connections =
          [ Auth_models.Credential_connection
              { id = "c1"; label = "Main"; method_name = "key";
                status = Some { Auth_models.message = "expired"; url = Some "https://x.test/login" };
                identity = Some "user@x" };
            Auth_models.Env_connection { name = "API_KEY"; status = None } ];
        experimental_status = Some { Auth_models.message = "beta"; url = None } };
      { id = "plain"; name = "Plain"; metadata_source = None;
        methods = [ Auth_login.Key_method { label = None; form = Some [ choice; empty_custom; float_field ] } ];
        connections = [];
        experimental_status = None } ]
  in
  List.iter
    (fun j -> Printf.printf "i %s\n" (jdump j))
    (Server_seed.integrations integrations)

(* --- worktrees / permission_saved --- *)

let s_misc () =
  Printf.printf "== worktrees\n";
  List.iter
    (fun j -> Printf.printf "w %s\n" (jdump j))
    (Server_seed.git_worktrees (Filename.concat work "gitrepo"));
  Printf.printf "== worktrees_none\n";
  List.iter
    (fun j -> Printf.printf "w %s\n" (jdump j))
    (Server_seed.git_worktrees (Filename.concat work "fixdir"));
  Printf.printf "== permission_saved\n";
  List.iter
    (fun j -> Printf.printf "ps %s\n" (jdump j))
    (Server_seed.permission_saved ~project_id:"proj1"
       [ ("read", "/a"); ("edit", "/b") ])

(* --- policies --- *)

let policy action resource effect =
  Json.Object
    [ ("action", Json.String action); ("resource", Json.String resource);
      ("effect", Json.String effect) ]

let policies_case label entries =
  Printf.printf "== %s\n" label;
  List.iter
    (fun j -> Printf.printf "pol %s\n" (jdump j))
    (Server_seed.policies entries);
  Printf.printf "-- eval\n";
  List.iter
    (fun j -> Printf.printf "pol %s\n" (jdump j))
    (Server_seed.policies_evaluation entries)

let s_policies () =
  policies_case "pol_basic"
    [ doc (cfg ~policies:[ policy "tool.use" "bash" "deny"; policy "provider.use" "*" "allow" ] ()) ];
  policies_case "pol_legacy"
    [ doc (cfg ~policies:[ policy "integration.use" "mcp:server1" "allow"; policy "integration.use" "skill:s1" "deny"; policy "integration.use" "plugin:p1" "allow"; policy "integration.use" "other:x" "allow"; policy "integration.use" "nocolon" "deny" ] ()) ];
  policies_case "pol_invalid"
    [ doc (cfg ~policies:[ policy "bogus" "x" "allow"; policy "tool.use" "x" "maybe"; json_of {|{"action":"tool.use"}|}; json_of {|"str"|} ] ()) ];
  policies_case "pol_message"
    [ doc (cfg ~policies:[ Json.Object [ ("action", Json.String "tool.use"); ("resource", Json.String "x"); ("effect", Json.String "deny"); ("message", Json.String "custom") ] ] ()) ];
  policies_case "pol_integration_org"
    [ Config_load.Integration { integration_id = "i"; organization = Some "Acme"; info = cfg ~policies:[ policy "tool.use" "x" "deny" ] () };
      Config_load.Integration { integration_id = "j"; organization = None; info = cfg ~policies:[ policy "tool.use" "y" "deny" ] () };
      Config_load.Integration { integration_id = "k"; organization = Some ""; info = cfg ~policies:[ policy "tool.use" "z" "deny" ] () } ];
  policies_case "pol_order"
    [ doc (cfg ~policies:[ policy "tool.use" "a" "allow"; policy "tool.use" "b" "deny" ] ());
      Config_load.Wellknown { integration_id = "w"; info = cfg ~policies:[ policy "tool.use" "c" "allow" ] () };
      Config_load.Directory "/d" ]

(* --- flags --- *)

let flags_case label channel env entries =
  Printf.printf "== %s\n" label;
  let getenv name = if name = "OPENCODE_FLAGS" then env else None in
  let states = Server_seed.resolve_flags ~getenv ~channel entries in
  List.iter
    (fun (key, (state : Server_seed.flag_state)) ->
      Printf.printf "f %s %d %s\n" key (if state.enabled then 1 else 0) state.source)
    states;
  Printf.printf "ui %s\n" (jdump (Server_seed.flag_ui_json states))

let s_flags () =
  flags_case "flags_local" "local" None [];
  flags_case "flags_stable" "stable" None [];
  flags_case "flags_dev" "dev" None [];
  flags_case "flags_env" "stable" (Some "todo, -artifacts, machines") [];
  flags_case "flags_env_all" "stable" (Some "all") [];
  flags_case "flags_env_dup" "stable" (Some "todo, -todo") [];
  flags_case "flags_env_spaces" "stable" (Some " todo ,,-machines,, ") [];
  flags_case "flags_env_opencode_api" "stable" (Some "opencode_api") [];
  flags_case "flags_config" "stable" None
    [ doc (cfg ~extra:[ ("experimental", json_of {|{"todo":true,"artifacts":false}|}) ] ()) ];
  flags_case "flags_config_all" "stable" None
    [ doc (cfg ~extra:[ ("experimental", json_of {|{"all_flags":true}|}) ] ()) ];
  flags_case "flags_config_last" "stable" None
    [ doc (cfg ~extra:[ ("experimental", json_of {|{"todo":true}|}) ] ());
      doc (cfg ~extra:[ ("experimental", json_of {|{"machines":true}|}) ] ()) ];
  flags_case "flags_env_beats_config" "local" (Some "-todo")
    [ doc (cfg ~extra:[ ("experimental", json_of {|{"todo":true}|}) ] ()) ];
  flags_case "flags_all_flags_last_wins" "stable" None
    [ doc (cfg ~extra:[ ("experimental", json_of {|{"all_flags":true}|}) ] ());
      doc (cfg ~extra:[ ("experimental", json_of {|{"all_flags":false}|}) ] ()) ]

(* --- seed + entries_json --- *)

let dump_state state =
  let names =
    [ "command"; "reference"; "skill"; "form"; "mcp"; "plugin"; "shell";
      "pty"; "worktree"; "permission"; "permission_saved"; "integration" ]
  in
  List.iter
    (fun name ->
      let items = !(Server_gap.collection state name) in
      Printf.printf "seed %s %d\n" name (List.length items);
      List.iter (fun j -> Printf.printf "  %s\n" (jdump j)) items)
    names;
  Printf.printf "project %S\n" state.Server_gap.project_id;
  Printf.printf "policies %d\n" (List.length state.Server_gap.policies);
  List.iter (fun j -> Printf.printf "  %s\n" (jdump j)) state.Server_gap.policies;
  Printf.printf "flags %s\n" (jdump state.Server_gap.flags)

let s_seed () =
  Printf.printf "== seed\n";
  let state = Server_gap.create () in
  let input : Server_seed.input =
    { config = cfg ~commands:[ ("deploy", json_of {|{"description":"D"}|}) ] ~automations:false ();
      entries =
        [ doc ~path:"/cfg/opencode.json"
            (cfg ~extra:[ ("references", json_of {|{"docs":"./docs"}|}); ("experimental", json_of {|{"todo":true}|}) ]
               ~policies:[ policy "tool.use" "bash" "deny" ] ());
          Config_load.Directory (Filename.concat work "fixdir") ];
      directory = Filename.concat work "gitrepo";
      home = "/home/u";
      repos = "/repos";
      project_id = "proj9";
      channel = "local";
      skills = [ skill "s1" "Skill One" None None "/p/s.md" "content" ];
      mcp_statuses = [ ({ Mcp.name = "srv"; status = Mcp.Connected; title = None }, Some "int") ];
      plugin_infos =
        [ { Plugin.id = Some "p1"; source = Plugin.Builtin;
            features = { server = true; tui = false; rpc = false; gui = false };
            state = Plugin.Active } ];
      integrations =
        [ { Auth_login.id = "prov"; name = "Provider"; metadata_source = None;
            methods = [ Auth_login.Env_method { names = [ "K" ] } ];
            connections = [];
            experimental_status = None } ];
      permission_saved = [ ("read", "/a") ];
      permission_requests = [ json_of {|{"id":"r1"}|} ];
      forms = [ json_of {|{"id":"f1"}|} ];
      shells = [ json_of {|{"id":"sh1"}|} ];
      ptys = [ json_of {|{"id":"pty1"}|} ] }
  in
  Server_seed.seed_with_mcp_prompts state input [ prompt "srv" "greet" (Some "Greet") ];
  dump_state state;
  Printf.printf "== entries_json\n";
  List.iter
    (fun j -> Printf.printf "e %s\n" (jdump j))
    (Server_seed.entries_json
       [ doc ~path:"/a/b.json" (cfg ~automations:true ~extra:[ ("experimental", json_of {|{"x":1}|}); ("watcher", json_of {|{"ignore":["a"]}|}) ] ());
         doc (cfg ());
         Config_load.Directory "/some/dir";
         Config_load.Integration { integration_id = "i"; organization = Some "Org"; info = cfg ~plugins:[ Json.String "p" ] () };
         Config_load.Wellknown { integration_id = "w"; info = cfg ~policies:[ policy "tool.use" "x" "allow" ] () } ])

let () =
  s_decode ();
  s_scan ();
  s_template ();
  s_commands ();
  s_references ();
  s_lists ();
  s_integrations ();
  s_misc ();
  s_policies ();
  s_flags ();
  s_seed ();
  Printf.printf "== done\n"
