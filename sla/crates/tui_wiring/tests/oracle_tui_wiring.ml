(* Oracle driver for tui_wiring: compiles the real
   lib/tui_wiring.ml against scripted dependency faces in
   oracle_src/ and dumps, per case, the result summary plus
   every face call (name + arguments) in order. The SLA
   harness mirrors these cases over its world table. *)

let root = "/tmp/ae6-tw"
let proj = root ^ "/proj"
let home = root ^ "/home"
let state_dir = root ^ "/state"
let config_dir = root ^ "/config"
let data_dir = root ^ "/data"

let sh cmd = ignore (Sys.command cmd)
let mkdir_p path = sh ("mkdir -p " ^ Filename.quote path)
let write_file path content =
  mkdir_p (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc
let read_file path =
  if not (Sys.file_exists path) then None
  else
    let ic = open_in_bin path in
    let buf = Buffer.create 256 in
    (try while true do Buffer.add_channel buf ic 4096 done
     with End_of_file -> ());
    close_in ic;
    Some (Buffer.contents buf)

let reset_fs () =
  sh ("rm -rf " ^ Filename.quote root);
  mkdir_p proj; mkdir_p home; mkdir_p state_dir;
  mkdir_p config_dir; mkdir_p data_dir

let reset () =
  Twlog.reset ();
  reset_fs ();
  Global_paths.current_paths :=
    { Global_paths.state = state_dir; config = config_dir;
      data = data_dir; cache = root ^ "/cache" };
  Model_preference.current :=
    { Model_preference.favorite = []; recent = []; variants = [] };
  Permission.pending := [];
  Session_execution.active := [];
  Logging.recent_items := [];
  Tui_sidebar.stored_tabs := [];
  Tui_themes.discover_result :=
    ({ Tui_themes.names = [ "opencode"; "custom" ] }, true);
  Session_deep.fork_result := Error `Session_not_found;
  Session_deep.revert_result := Ok ();
  Tui_data.stash_entries := [];
  Tui_data.turn_files_result := [];
  Tui_data.diff_result := ([], None);
  Form_present.presenter := None;
  Prompt_attach.clipboard_result := None;
  Drive_ui.harness_slot := None;
  Tui_app.messages_table := [];
  Tui_app.sessions_table := [];
  Tui_app.render_lines_result := [];
  Tui_app.goal_command_hook := None;
  Unix.set_clock 1000.0;
  Thread.delay_budget := 1000000;
  Unix.putenv "HOME" home;
  Unix.putenv "TMPDIR" (root ^ "/tmp");
  Unix.putenv "OPENCODE_DRIVE" "";
  Unix.chdir proj

let queues_used =
  [ "clock"; "reader"; "reader_pending"; "step"; "submit";
    "dequeue"; "tick"; "drive"; "dialog_step"; "dialog_mouse";
    "form_step"; "form_mouse"; "form_nav"; "editor";
    "git_branch"; "pty_create"; "pty_attach"; "pty_attach_data";
    "pty_attach_end"; "cursor"; "cursor_style"; "graphics";
    "goal_changed"; "diff_base_timeout"; "drive_running";
    "focus_repaint"; "dialog_search"; "dialog_action";
    "dialog_clear"; "drive_manifest" ]

let case name f =
  let mode = if Array.length Sys.argv > 1 then Sys.argv.(1) else "" in
  let allowed =
    match mode with
    | "" -> true
    | "non_tty1" -> name = "run_non_tty"
    | "non_tty2" -> name = "run_non_tty_eof"
    | _ -> false
  in
  if not allowed then ()
  else begin
  reset ();
  Printf.printf "case.%s\n" name;
  (try f ()
   with exn ->
     Printf.printf "result.raised=%s\n"
       (Twlog.esc (Printexc.to_string exn)));
  List.iter (fun e -> Printf.printf "log.%s\n" e) (Twlog.dump ());
  List.iter
    (fun q ->
      let n = Twlog.peek_len q in
      if n > 0 then Printf.printf "queue_left.%s=%d\n" q n)
    queues_used;
  flush stdout
  end

let out fmt = Printf.ksprintf (fun s -> print_endline ("result." ^ s)) fmt
let esc = Twlog.esc
let opt_s = Twlog.opt_s
let bool_s = Twlog.bool_s
let list_s = Twlog.list_s

(* ---- fixtures ---- *)
let model ?(status = "active") ?(input = []) ?(variants = [])
    ?(cost = []) ~provider_id ~model_id ~name ~limit () :
    Models_catalog.model_info =
  { Models_catalog.provider_id; model_id; name; status;
    capabilities = { Models_catalog.input; output = [] };
    limit_context = limit;
    variants = List.map (fun id -> { Models_catalog.id }) variants;
    cost =
      List.map
        (fun (i, o) -> ({ Models_catalog.input = i; output = o } : Models_catalog.cost))
        cost;
    release = "" }

let catalog_fixture : Models_catalog.catalog =
  [ { Models_catalog.provider =
        { Models_catalog.id = "opencode"; name = "OpenCode" };
      models =
        [ model ~provider_id:"opencode" ~model_id:"free-1"
            ~name:"Free One" ~limit:200000 ~input:[ "text"; "pdf" ]
            ~variants:[ "high" ] ~cost:[ (0.0, 0.0) ] ();
          model ~provider_id:"opencode" ~model_id:"paid-1"
            ~name:"Paid One" ~limit:1234567 ~input:[ "image" ]
            ~cost:[ (1.0, 2.0) ] ();
          model ~status:"deprecated" ~provider_id:"opencode"
            ~model_id:"old-1" ~name:"Old" ~limit:1000 () ] };
    { Models_catalog.provider =
        { Models_catalog.id = "acme"; name = "Acme" };
      models =
        [ model ~provider_id:"acme" ~model_id:"a1" ~name:"A One"
            ~limit:999 ~cost:[ (0.0, 1.0) ] ();
          model ~status:"unavailable" ~provider_id:"acme"
            ~model_id:"a2" ~name:"A Two" ~limit:1000 () ] } ]

let agents_fixture : Agent.registry =
  [ { Agent.id = "build"; description = Some "Build agent";
      hidden = false; color = Some "red"; mode = Agent.Primary };
    { Agent.id = "plan"; description = None; hidden = false;
      color = None; mode = Agent.All };
    { Agent.id = "sub"; description = Some "Sub"; hidden = false;
      color = Some "blue"; mode = Agent.Subagent };
    { Agent.id = "ghost"; description = None; hidden = true;
      color = None; mode = Agent.Primary } ]

let assistant ?tokens ?cost ?error ?(content = []) ~id () =
  Message.Assistant
    { tokens; cost;
      model = { Message.providerID = "opencode"; id = "free-1" };
      content; error; id }

let tokens i o r cr cw : Message.tokens =
  { input = i; output = o; reasoning = r;
    cache_read = cr; cache_write = cw }

let session_fixture ?(history = []) ~id ~title ~directory () =
  Session.make ~id ~title ~directory ~projectID:"proj-1"
    ~created:1700000000000L ~updated:1700003600000L ~history ()

let store_fixture () =
  Session_store.make
    [ session_fixture ~id:"s1" ~title:(Some "First")
        ~directory:proj ();
      session_fixture ~id:"s2" ~title:None ~directory:"/elsewhere" ();
      session_fixture ~id:"s3" ~title:(Some "Third")
        ~directory:proj () ]

let settings_fixture entries =
  let stored (setting : Tui_dialogs.setting) =
    let value = List.assoc_opt setting.Tui_dialogs.id entries in
    Twlog.logf "settings_stored path=[%s] -> %s"
      (list_s setting.Tui_dialogs.path)
      (match value with
       | Some v -> Tui_dialogs.setting_value_s v
       | None -> "-");
    value
  in
  stored

let data_summary (d : Tui_wiring.data) =
  Printf.sprintf
    "models=[%s] agents=[%s] colors=[%s] sessions=[%s] all=%s pinned=[%s] tabs=%s candidates=%s commands=[%s] themes=%s theme=%s/%s screens=%s usage_lines=[%s] usage_view=%s integrations=[%s] mcp=[%s] failed=%d skills=%s debug=[%s] variants=[%s] limits=[%s] plugin_commands=[%s] workspace=%s default=%s goal=%s"
    (String.concat ";" (List.map Tui_dialog.model_entry_s d.models))
    (String.concat ";"
       (List.map (fun (k, v) -> esc k ^ "=" ^ opt_s v) d.agents))
    (String.concat ";"
       (List.map (fun (k, v) -> esc k ^ "=" ^ opt_s v)
          d.agent_colors))
    (String.concat ";"
       (List.map Tui_dialog.session_entry_s d.sessions))
    (bool_s d.session_all_projects) (list_s d.session_pinned)
    (bool_s d.session_tabs_enabled)
    (Tui_input.candidates_s d.candidates)
    (String.concat ";" (List.map Tui_dialog.command_s d.commands))
    (Tui_themes.registry_s d.themes) (esc d.theme_name)
    (Tui_theme.mode_s d.theme_mode)
    (Tui_screens.data_s d.screens) (list_s d.usage_lines)
    (Tui_dialogs.usage_view_s d.usage_view)
    (String.concat ";"
       (List.map
          (fun (i : Connect.integration) ->
            esc i.Connect.id ^ ":" ^ esc i.Connect.name)
          d.integrations))
    (String.concat ";" (List.map Tui_dialogs.mcp_server_s d.mcp_servers))
    d.plugin_failed (Tui_dialogs.skill_load_s d.skills)
    (String.concat ";" (List.map Tui_dialogs.debug_entry_s d.debug_entries))
    (String.concat ";"
       (List.map (fun (k, vs) -> esc k ^ "=[" ^ list_s vs ^ "]")
          d.model_variants))
    (String.concat ";"
       (List.map
          (fun (k, v) -> esc k ^ "=" ^ string_of_int v)
          d.context_limits))
    (String.concat ";"
       (List.map Tui_plugin_js.command_s d.plugin_commands))
    (opt_s d.workspace_name)
    (match d.default_model with
     | Some (p, m) -> esc p ^ "/" ^ esc m
     | None -> "-")
    (match d.goal with
     | Some g -> Tui_screens.goal_view_s g
     | None -> "-")

let plugin_command_fixture ?id ?title ?(key = "plug.key")
    ?(palette = true) () : Tui_plugin_js.command =
  { Tui_plugin_js.id; key; title; group = Some "Plugins";
    description = Some "Plugin desc"; bind = Some "ctrl+k";
    suggested = true; palette; enabled = true;
    bind_disabled = false; layer_mode = "normal";
    layer_priority = 1; layer_enabled = true;
    layer_target_active = false; slash_name = Some "plug";
    slash_aliases = [ "alias1" ]; slash_arguments = false }

(* ---- snapshot cases ---- *)
let () =
  case "empty_data" (fun () ->
      out "data=%s" (data_summary Tui_wiring.empty_data));
  case "model_detail" (fun () ->
      let show label m =
        out "%s=%s" label (opt_s (Tui_wiring.model_detail m))
      in
      show "none"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M" ~limit:0 ());
      show "pdf_k"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M" ~limit:1500
           ~input:[ "pdf"; "image" ] ~variants:[ "high" ] ());
      show "k999"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M" ~limit:999 ());
      show "k1000"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M" ~limit:1000 ());
      show "k1499"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M" ~limit:1499 ());
      show "m1"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M"
           ~limit:1000000 ());
      show "m1234567"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M"
           ~limit:1234567 ());
      show "m999999"
        (model ~provider_id:"p" ~model_id:"m" ~name:"M" ~limit:999999
           ()));
  case "models_of_catalog" (fun () ->
      Model_preference.current :=
        { Model_preference.favorite =
            [ { Model_preference.provider_id = "acme";
                model_id = "a1" } ];
          recent =
            [ { Model_preference.provider_id = "opencode";
                model_id = "paid-1" };
              { Model_preference.provider_id = "opencode";
                model_id = "free-1" } ];
          variants = [] };
      let models = Tui_wiring.models_of_catalog catalog_fixture in
      out "models=[%s]"
        (String.concat ";" (List.map Tui_dialog.model_entry_s models));
      let ws =
        Tui_wiring.models_of_catalog ~workspace_name:"opencode"
          catalog_fixture
      in
      out "ws_models=[%s]"
        (String.concat ";" (List.map Tui_dialog.model_entry_s ws));
      let ws2 =
        Tui_wiring.models_of_catalog ~workspace_name:"" catalog_fixture
      in
      out "ws2_count=%d" (List.length ws2));
  case "agents" (fun () ->
      out "agents=[%s]"
        (String.concat ";"
           (List.map
              (fun (k, v) -> esc k ^ "=" ^ opt_s v)
              (Tui_wiring.agents_of_registry agents_fixture)));
      out "colors=[%s]"
        (String.concat ";"
           (List.map
              (fun (k, v) -> esc k ^ "=" ^ opt_s v)
              (Tui_wiring.agent_colors_of_registry agents_fixture)));
      out "mention=[%s]"
        (String.concat ";"
           (List.map
              (fun (k, v) -> esc k ^ "=" ^ opt_s v)
              (Tui_wiring.mention_agents_of_registry agents_fixture))));
  case "session_title_entry" (fun () ->
      let show label s =
        out "%s title=%s entry=%s" label
          (esc (Tui_wiring.session_title_fallback s))
          (Tui_dialog.session_entry_s
             (Tui_wiring.session_entry_of ~directory:proj s))
      in
      show "titled"
        (session_fixture ~id:"s1" ~title:(Some "Hello")
           ~directory:proj ());
      show "new"
        (Session.make ~id:"s2" ~title:None ~directory:proj
           ~projectID:"p" ~created:0L ~updated:0L ());
      show "child"
        (Session.make ~id:"s3" ~title:None ~directory:"/other/deep"
           ~projectID:"p" ~parentID:"parent" ~subpath:"sub/dir"
           ~created:1700000000000L ~updated:1700000000000L
           ~archived:1700001000000L ());
      Permission.pending :=
        [ { Permission.session_id = "s1"; id = "perm-1" } ];
      Session_execution.active := [ "s2" ];
      show "pending"
        (session_fixture ~id:"s1" ~title:(Some "P") ~directory:proj ());
      show "active"
        (session_fixture ~id:"s2" ~title:(Some "A") ~directory:proj ());
      show "longdir"
        (session_fixture ~id:"s4" ~title:(Some "L")
           ~directory:"/very/long/directory/name/over/twentyfive" ()));
  case "sessions_of_store" (fun () ->
      let store = store_fixture () in
      let show label limit =
        out "%s=[%s]" label
          (String.concat ";"
             (List.map Tui_dialog.session_entry_s
                (Tui_wiring.sessions_of_store ~directory:proj ~limit
                   store)))
      in
      show "limit0" 0; show "limit1" 1; show "limit9" 9);
  case "json_files" (fun () ->
      out "list_path=%s" (esc (Tui_wiring.session_list_path ()));
      out "pinned_path=%s" (esc (Tui_wiring.pinned_path ()));
      out "missing=%s"
        (match Tui_wiring.read_json_file (proj ^ "/nope.json") with
         | Some j -> esc (Json.to_string j)
         | None -> "-");
      write_file (proj ^ "/a.json")
        "// comment\n{\"a\":1,\"a\":2,\"b\":[1,2,],}";
      out "jsonc=%s"
        (match Tui_wiring.read_json_file (proj ^ "/a.json") with
         | Some j -> esc (Json.to_string j)
         | None -> "-");
      write_file (proj ^ "/bad.json") "{oops";
      out "bad=%s"
        (match Tui_wiring.read_json_file (proj ^ "/bad.json") with
         | Some j -> esc (Json.to_string j)
         | None -> "-");
      Tui_wiring.write_json_file (proj ^ "/nested/deep/out.json")
        (Json.Object [ ("x", Json.Number "3") ]);
      out "written=%s"
        (opt_s (read_file (proj ^ "/nested/deep/out.json")));
      out "tmp_left=%s"
        (bool_s
           (Sys.file_exists (proj ^ "/nested/deep/out.json.tmp"))));
  case "all_projects_pinned" (fun () ->
      out "default_global=%s"
        (bool_s (Tui_wiring.load_session_all_projects ~tabs_scope:"global"));
      out "default_cwd=%s"
        (bool_s (Tui_wiring.load_session_all_projects ~tabs_scope:"cwd"));
      Tui_wiring.save_session_all_projects false;
      out "saved=%s"
        (opt_s (read_file (Tui_wiring.session_list_path ())));
      out "loaded=%s"
        (bool_s (Tui_wiring.load_session_all_projects ~tabs_scope:"global"));
      write_file (Tui_wiring.session_list_path ())
        "{\"allProjects\":\"yes\"}";
      out "nonbool=%s"
        (bool_s (Tui_wiring.load_session_all_projects ~tabs_scope:"cwd"));
      out "pinned_empty=[%s]" (list_s (Tui_wiring.load_pinned ()));
      Tui_wiring.save_pinned [ "s1"; "s2" ];
      out "pinned_saved=%s"
        (opt_s (read_file (Tui_wiring.pinned_path ())));
      out "pinned=[%s]" (list_s (Tui_wiring.load_pinned ()));
      write_file (Tui_wiring.pinned_path ()) "[\"a\",3,\"b\",null]";
      out "pinned_mixed=[%s]" (list_s (Tui_wiring.load_pinned ())));
  case "tabs_settings" (fun () ->
      let show label entries =
        let stored = settings_fixture entries in
        out "%s enabled=%s scope=%s" label
          (bool_s (Tui_wiring.tabs_enabled_of stored))
          (esc (Tui_wiring.tabs_scope_of stored))
      in
      show "none" [];
      show "off" [ ("tabs.mode", Tui_dialogs.SString "off") ];
      show "on_cwd"
        [ ("tabs.mode", Tui_dialogs.SString "on");
          ("tabs.scope", Tui_dialogs.SString "cwd") ];
      show "other" [ ("tabs.scope", Tui_dialogs.SString "weird") ]);
  case "file_candidates" (fun () ->
      write_file (proj ^ "/a.txt") "a";
      write_file (proj ^ "/b.md") "b";
      write_file (proj ^ "/sub/c.txt") "c";
      write_file (proj ^ "/sub/deep/d.txt") "d";
      write_file (proj ^ "/.git/config") "g";
      write_file (proj ^ "/node_modules/pkg/index.js") "n";
      write_file (proj ^ "/_build/out") "o";
      let show label entries =
        out "%s=[%s]" label
          (String.concat ";"
             (List.map Tui_input.option_entry_s entries))
      in
      show "all" (Tui_wiring.file_candidates proj);
      show "cap2" (Tui_wiring.file_candidates ~cap:2 proj);
      show "prefix"
        (Tui_wiring.file_candidates ~prefix:"ref/"
           ~kind:Tui_input.OReference proj);
      show "missing" (Tui_wiring.file_candidates (proj ^ "/nope")));
  case "candidates_of" (fun () ->
      write_file (proj ^ "/a.txt") "a";
      write_file (root ^ "/ref/r.txt") "r";
      let c =
        Tui_wiring.candidates_of
          ~skills:
            [ { Tui_dialogs.id = "skill1";
                description = Some "Skill one" } ]
          ~references:
            [ { Tui_wiring.ref_name = "ref";
                ref_path = root ^ "/ref";
                ref_description = Some "Ref";
                ref_hidden = false };
              { Tui_wiring.ref_name = "hid";
                ref_path = root ^ "/ref"; ref_description = None;
                ref_hidden = true } ]
          ~server_commands:[ ("srv", Some "Server cmd") ]
          ~goal_enabled:true
          ~plugin_commands:
            [ plugin_command_fixture ~id:"plug.cmd"
                ~title:"Plug Cmd" ();
              plugin_command_fixture ~key:"noid" () ]
          ~directory:proj
          ~agents:[ ("build", Some "Build agent") ]
          ~commands:[] ()
      in
      out "candidates=%s" (Tui_input.candidates_s c);
      let c2 =
        Tui_wiring.candidates_of ~files:false ~goal_enabled:false
          ~plugin_commands:[] ~directory:proj ~agents:[] ~commands:[]
          ()
      in
      out "candidates2=%s" (Tui_input.candidates_s c2))

let usage_view_fixture =
  Tui_dialogs.Usage_limits_view
    { rows =
        [ { Tui_dialogs.usage_value = "opencode/free-1";
            usage_footer = Some "$12.50 left";
            usage_footer_danger = true };
          { Tui_dialogs.usage_value = "acme/a1";
            usage_footer = Some "$abc left";
            usage_footer_danger = false };
          { Tui_dialogs.usage_value = "acme/a2";
            usage_footer = None; usage_footer_danger = false } ];
      title = "Usage" }

let () =
  case "usage_todos" (fun () ->
      let show label session =
        let t, cost, m = Tui_wiring.usage_of_session session in
        out "%s tokens=%s cost=%s model=%s todos=[%s]" label
          (Twlog.int_opt_s t) (Twlog.float_bits cost)
          (match m with
           | Some m -> esc m.Message.providerID ^ "/" ^ esc m.Message.id
           | None -> "-")
          (String.concat ";"
             (List.map Tui_sidebar.todo_s
                (Tui_wiring.todos_of_session session)))
      in
      show "empty"
        (session_fixture ~id:"s1" ~title:None ~directory:proj ());
      show "usage"
        (session_fixture ~id:"s1" ~title:None ~directory:proj
           ~history:
             [ Message.User { text = "hi"; id = "u1" };
               assistant ~id:"a1"
                 ~tokens:(tokens 100.0 50.0 10.0 5.0 2.0) ~cost:1.5
                 ();
               assistant ~id:"a2"
                 ~tokens:(tokens 200.0 0.0 0.0 0.0 0.0) () ]
           ());
      show "zero"
        (session_fixture ~id:"s1" ~title:None ~directory:proj
           ~history:
             [ assistant ~id:"a1" ~tokens:(tokens 0.0 0.0 0.0 0.0 0.0)
                 ~cost:0.25 () ]
           ());
      let todo_input =
        Message.Object
          [ ( "todos",
              Message.Array
                [ Message.Object
                    [ ("content", Message.String "first");
                      ("status", Message.String "completed") ];
                  Message.Object
                    [ ("content", Message.String "second");
                      ("status", Message.String "in_progress") ];
                  Message.Object
                    [ ("content", Message.String "third") ];
                  Message.String "junk" ] ) ]
      in
      show "todos"
        (session_fixture ~id:"s1" ~title:None ~directory:proj
           ~history:
             [ assistant ~id:"a1"
                 ~content:
                   [ Message.Tool
                       { name = "todowrite";
                         state =
                           Message.Completed
                             { input =
                                 [ ("todos", Message.Array []) ];
                               output = "" };
                         call_id = "c0" };
                     Message.Tool
                       { name = "todowrite";
                         state =
                           Message.Completed
                             { input =
                                 [ ("todos",
                                    match todo_input with
                                    | Message.Object fields ->
                                        List.assoc "todos" fields
                                    | _ -> Message.Null) ];
                               output = "" };
                         call_id = "c1" };
                     Message.Tool
                       { name = "bash";
                         state = Message.Pending; call_id = "c2" } ]
                 () ]
           ()));
  case "limit_of_usage" (fun () ->
      let show label view p m =
        out "%s=%s" label
          (match Tui_wiring.limit_of_usage view p m with
           | Some (left, danger) ->
               Twlog.float_bits left ^ ":" ^ bool_s danger
           | None -> "-")
      in
      show "match" usage_view_fixture "opencode" "free-1";
      show "invalid" usage_view_fixture "acme" "a1";
      show "nofooter" usage_view_fixture "acme" "a2";
      show "nomatch" usage_view_fixture "x" "y";
      show "lines"
        (Tui_dialogs.Usage_lines_view [ "a" ]) "opencode" "free-1");
  case "sidebar_of" (fun () ->
      Twlog.set_queue "git_branch" [ "main" ];
      let session =
        session_fixture ~id:"s1" ~title:(Some "Side") ~directory:proj
          ~history:
            [ assistant ~id:"a1"
                ~tokens:(tokens 1000.0 500.0 0.0 0.0 0.0) ~cost:2.0
                () ]
          ()
      in
      let sb =
        Tui_wiring.sidebar_of ~context_limit:10000
          ~context_limits:[ ("opencode/free-1", 3000) ]
          ~usage_view:usage_view_fixture ~provider:"opencode"
          ~model:"free-1"
          ~mcp_servers:
            [ { Tui_dialogs.name = "m1"; status = "connected" };
              { Tui_dialogs.name = "m2"; status = "weird" } ]
          ~onboarding:true ~directory:proj
          ~theme:Tui_theme.default ~color_enabled:true session
      in
      out "sidebar=%s" (Tui_sidebar.sidebar_s sb);
      let prev =
        Tui_sidebar.create_sidebar ~visible:false ~mcp_open:true
          ~todo_open:false ~scroll:7 ~title:"Old" ~title_pending:false
          ~cost:0.0 ~limit_danger:false ~mcp:[] ~todos:[]
          ~onboarding:false ~directory:proj ~theme:Tui_theme.default
          ~color_enabled:false ()
      in
      let sb2 =
        Tui_wiring.sidebar_of ~previous:prev ~directory:home
          ~theme:Tui_theme.default ~color_enabled:false session
      in
      out "sidebar2=%s" (Tui_sidebar.sidebar_s sb2));
  case "palette_commands" (fun () ->
      let cmds =
        Tui_wiring.palette_commands
          [ plugin_command_fixture ~id:"plug.cmd" ~title:"Plug" ();
            plugin_command_fixture ~key:"binding:ctrl+x" ();
            { (plugin_command_fixture ~key:"plain" ()) with
              Tui_plugin_js.title = None; group = None; bind = None;
              palette = true } ]
      in
      out "commands=[%s]"
        (String.concat ";" (List.map Tui_dialog.command_s cmds)));
  case "data_of" (fun () ->
      write_file (proj ^ "/a.txt") "a";
      let d =
        Tui_wiring.data_of
          ~plugin_commands:
            [ plugin_command_fixture ~id:"plug.cmd" ~title:"Plug" () ]
          ~server_commands:[ ("srv", Some "Server") ]
          ~settings_stored:
            (settings_fixture
               [ ("theme.name", Tui_dialogs.SString "custom");
                 ("theme.mode", Tui_dialogs.SString "light");
                 ("tabs.scope", Tui_dialogs.SString "global") ])
          ~integrations:
            [ { Connect.id = "int1"; name = "Integration" } ]
          ~mcp_servers:
            [ { Tui_dialogs.name = "m1"; status = "connected" } ]
          ~skills:
            (Tui_dialogs.Loaded
               [ { Tui_dialogs.id = "skill1";
                   description = Some "Skill" } ])
          ~usage_lines:[ "line1" ] ~usage_view:usage_view_fixture
          ~debug_entries:
            [ { Tui_dialogs.label = "k"; value = "v" } ]
          ~default_model:("opencode", "free-1")
          ~goal:{ Tui_screens.text = "goal"; status = "active" }
          ~directory:proj ~catalog:catalog_fixture
          ~agents:agents_fixture ~store:(store_fixture ()) ()
      in
      out "data=%s" (data_summary d);
      Tui_themes.discover_result :=
        ({ Tui_themes.names = [ "opencode" ] }, false);
      let d2 =
        Tui_wiring.data_of ~light:true
          ~settings_stored:(settings_fixture [])
          ~skills:(Tui_dialogs.Failed "boom")
          ~directory:proj ~catalog:[] ~agents:[]
          ~store:(Session_store.make []) ()
      in
      out "data2=%s" (data_summary d2);
      out "onboarding_empty=%s"
        (bool_s (Tui_wiring.onboarding_of Tui_wiring.empty_data));
      Twlog.set_flag "onboarding_dismissed" true;
      out "onboarding_dismissed=%s"
        (bool_s (Tui_wiring.onboarding_of d)))

(* ---- scripted hooks (mirror SLA hook face) ---- *)
let hook_script name detail default =
  let script = Twlog.pop_or name default in
  Twlog.logf "hook.%s %s -> %s" name detail (esc script);
  script

let scripted_session script =
  if script = "-" then None
  else List.find_opt (fun (s : Session.t) -> s.Session.id = script)
      !Tui_app.sessions_table

let unit_result script =
  if String.length script >= 6 && String.sub script 0 6 = "error:"
  then Error (String.sub script 6 (String.length script - 6))
  else Ok ()

let parse_diff_script script =
  if script = "-" then ([], None)
  else
    let files =
      match Twlog.field script 0 with
      | "" -> []
      | names ->
          List.map
            (fun path ->
              { Tui_feature.path; additions = 1; deletions = 2 })
            (String.split_on_char ',' names)
    in
    let detail =
      match Twlog.field script 1 with
      | "" | "-" -> None
      | d -> Some d
    in
    (files, detail)

let scripted_data script : Tui_wiring.data =
  let data = ref Tui_wiring.empty_data in
  let theme = Twlog.field script 0 in
  if theme <> "" then data := { !data with theme_name = theme };
  let key = Twlog.field script 1 in
  (match String.split_on_char '/' key with
   | [ provider; model_id ] when key <> "" ->
       data :=
         { !data with
           default_model = Some (provider, model_id);
           models =
             [ { Tui_dialog.provider_id = provider;
                 provider_name = "Provider"; model_id; name = "Model";
                 favorite = false; favorite_rank = None;
                 detail_text = None; recent_rank = None; free = false } ];
           context_limits = [ (key, 1000) ];
           model_variants = [ (key, [ "high" ]) ] }
   | _ -> ());
  let failed = Twlog.field script 2 in
  if failed <> "" then
    data :=
      { !data with
        plugin_failed =
          (match int_of_string_opt failed with Some n -> n | None -> 0) };
  !data

let dialog_request_of_script script : Tui_plugin_js.dialog_request =
  let opt i =
    match Twlog.field script i with "-" | "" -> None | v -> Some v
  in
  let options =
    match Twlog.field script 11 with
    | "" -> []
    | text ->
        List.map
          (fun item ->
            match String.split_on_char ':' item with
            | title :: rest ->
                let get i =
                  match List.nth_opt rest i with
                  | Some ("-" | "") | None -> None
                  | Some v -> Some v
                in
                { Tui_plugin_js.option_title = title;
                  option_description = get 0; option_footer = get 1;
                  option_category = get 2;
                  option_disabled =
                    (match List.nth_opt rest 3 with
                     | Some "1" -> true
                     | _ -> false) }
            | [] ->
                { Tui_plugin_js.option_title = ""; option_description = None;
                  option_footer = None; option_category = None;
                  option_disabled = false })
          (String.split_on_char ',' text)
  in
  let actions =
    match Twlog.field script 12 with
    | "" -> []
    | text ->
        List.map
          (fun item ->
            match String.split_on_char ':' item with
            | title :: rest ->
                { Tui_plugin_js.action_title = title;
                  action_bind =
                    (match List.nth_opt rest 0 with
                     | Some ("-" | "") | None -> None
                     | Some v -> Some v);
                  action_selection =
                    (match List.nth_opt rest 1 with
                     | Some v -> v
                     | None -> "none") }
            | [] ->
                { Tui_plugin_js.action_title = ""; action_bind = None;
                  action_selection = "none" })
          (String.split_on_char ',' text)
  in
  { Tui_plugin_js.kind = Twlog.field script 0;
    title = Twlog.field script 1; message = opt 2;
    size = Twlog.field script 3;
    centered = Twlog.field script 4 = "1";
    cancel_label = opt 5; confirm_label = opt 6;
    placeholder = opt 7; description = opt 8; value = opt 9;
    current_index =
      (match opt 10 with
       | Some v -> int_of_string_opt v
       | None -> None);
    options; actions;
    search_fn =
      (if Twlog.field script 13 = "1" then
         Some
           (fun query ->
             let s = Twlog.pop_or "dialog_search" "-" in
             let result =
               if s = "-" then None
               else if s = "" then Some []
               else
                 Some
                   (List.filter_map int_of_string_opt
                      (String.split_on_char ',' s))
             in
             Twlog.logf "dialog.search query=%s -> %s" (esc query)
               (match result with
                | None -> "-"
                | Some idx ->
                    "[" ^ String.concat ","
                      (List.map string_of_int idx) ^ "]");
             result)
       else None);
    action_fn =
      (if Twlog.field script 14 = "1" then
         Some
           (fun index selected ->
             let s = Twlog.pop_or "dialog_action" "ok" in
             Twlog.logf "dialog.action index=%d selected=%s -> %s"
               index (Twlog.int_opt_s selected) (esc s))
       else None);
    clear_poll =
      (fun () ->
        let s = Twlog.pop_or "dialog_clear" "none" in
        Twlog.logf "dialog.clear_poll -> %s" (esc s);
        if s = "clear" then `Clear
        else if String.length s >= 4 && String.sub s 0 4 = "set:"
        then `Set (Twlog.field s 1, Twlog.field s 2 = "1")
        else `None) }

let scripted_hooks () : Tui_wiring.hooks =
  let state_hook name state detail =
    let script =
      hook_script name
        (Printf.sprintf "state_v=%d %s" state.Tui_app.version detail)
        "0"
    in
    Tui_app.apply_patch state (Twlog.field script 0)
      (Twlog.field script 1) (Twlog.field script 2)
  in
  { Tui_wiring.on_command =
      (fun command -> hook_script "on_command" (esc command) "1" = "1");
    on_service_restart =
      (fun () -> unit_result (hook_script "on_service_restart" "" "ok"));
    on_location_reload =
      (fun () -> unit_result (hook_script "on_location_reload" "" "ok"));
    on_activate_session =
      (fun state id ->
        scripted_session
          (hook_script "on_activate_session"
             (Printf.sprintf "state_v=%d id=%s" state.Tui_app.version
                (esc id))
             "-"));
    on_session_lookup =
      (fun id ->
        match scripted_session (hook_script "on_session_lookup" (esc id) "-") with
        | Some s -> Some (Tui_wiring.session_entry_of s)
        | None -> None);
    on_session_changed =
      (fun s ->
        ignore (hook_script "on_session_changed" (esc s.Session.id) "ok"));
    on_model_selected =
      (fun id -> ignore (hook_script "on_model_selected" (esc id) "ok"));
    on_agent_selected =
      (fun id -> ignore (hook_script "on_agent_selected" (esc id) "ok"));
    on_theme_selected =
      (fun id -> ignore (hook_script "on_theme_selected" (esc id) "ok"));
    on_shell =
      (fun command ->
        unit_result (hook_script "on_shell" (esc command) "ok"));
    on_connect_selected =
      (fun state id -> state_hook "on_connect_selected" state (esc id));
    on_connect_prompt_warning =
      (fun state -> state_hook "on_connect_prompt_warning" state "");
    on_connect_action =
      (fun state action ->
        state_hook "on_connect_action" state (Tui_app.action_s action));
    on_connect_poll =
      (fun state ->
        let script =
          hook_script "on_connect_poll"
            (Printf.sprintf "state_v=%d" state.Tui_app.version) "0"
        in
        ( Tui_app.apply_patch state (Twlog.field script 0)
            (Twlog.field script 1) (Twlog.field script 2),
          Twlog.field script 3 = "1" ));
    on_setting_changed =
      (fun id value ->
        ignore
          (hook_script "on_setting_changed"
             (esc id ^ "=" ^ Tui_dialogs.setting_value_s value) "ok"));
    on_mcp_toggle =
      (fun id -> ignore (hook_script "on_mcp_toggle" (esc id) "ok"));
    on_mcp_sign_in =
      (fun state id -> state_hook "on_mcp_sign_in" state (esc id));
    on_debug_copy =
      (fun text -> hook_script "on_debug_copy" (esc text) "1" = "1");
    on_rename_submit =
      (fun id title ->
        unit_result
          (hook_script "on_rename_submit" (esc id ^ ":" ^ esc title)
             "ok"));
    on_session_delete =
      (fun id ->
        unit_result (hook_script "on_session_delete" (esc id) "ok"));
    on_session_pin_toggle =
      (fun id ->
        ignore (hook_script "on_session_pin_toggle" (esc id) "ok"));
    on_session_all_projects =
      (fun value ->
        ignore
          (hook_script "on_session_all_projects" (bool_s value) "ok"));
    on_secret_submit =
      (fun name value ->
        unit_result
          (hook_script "on_secret_submit" (esc name ^ ":" ^ esc value)
             "ok"));
    on_secret_remove =
      (fun name ->
        unit_result (hook_script "on_secret_remove" (esc name) "ok"));
    on_open_selected =
      (fun target ->
        let kind, id =
          match target with
          | Tui_screens.Open_session id -> ("session", id)
          | Tui_screens.Open_project id -> ("project", id)
        in
        scripted_session
          (hook_script "on_open_selected" (kind ^ ":" ^ esc id) "-"));
    on_open_new_worktree =
      (fun project_id name ->
        let script =
          hook_script "on_open_new_worktree"
            (esc project_id ^ ":" ^ opt_s name)
            "error:Worktrees unavailable"
        in
        match unit_result script with
        | Error e -> Error e
        | Ok () -> (
            match scripted_session script with
            | Some s -> Ok s
            | None -> Error "no session"));
    on_experiment_changed =
      (fun id next ->
        ignore
          (hook_script "on_experiment_changed"
             (esc id ^ ":" ^ bool_s next) "ok"));
    on_stash_selected =
      (fun id ->
        match hook_script "on_stash_selected" (esc id) "-" with
        | "-" -> None
        | text -> Some text);
    on_stash_delete =
      (fun id -> ignore (hook_script "on_stash_delete" (esc id) "ok"));
    on_update_action =
      (fun action ->
        ignore
          (hook_script "on_update_action"
             (Tui_screens.update_action_s action) "ok"));
    on_workspace_delete =
      (fun id ->
        ignore (hook_script "on_workspace_delete" (esc id) "ok"));
    on_workspace_refresh =
      (fun () -> ignore (hook_script "on_workspace_refresh" "" "ok"));
    on_workspace_move =
      (fun state mode selection ->
        let mode_s = match mode with `Select -> "select" | `Move -> "move" in
        let script =
          hook_script "on_workspace_move"
            (Printf.sprintf "state_v=%d mode=%s selection=%s"
               state.Tui_app.version mode_s
               (Worktree.selection_s selection))
            "error:Workspaces unavailable"
        in
        match unit_result script with
        | Error e -> Error e
        | Ok () -> (
            match scripted_session script with
            | Some s -> Ok s
            | None -> Error "no session"));
    on_fork =
      (fun state before ->
        let script =
          hook_script "on_fork"
            (Printf.sprintf "state_v=%d before=%s" state.Tui_app.version
               (opt_s before))
            "error:Fork unavailable"
        in
        match unit_result script with
        | Error e -> Error e
        | Ok () -> (
            match scripted_session (Twlog.field script 0) with
            | Some s ->
                Ok
                  ( s,
                    match Twlog.field script 1 with
                    | "-" | "" -> None
                    | text -> Some text )
            | None -> Error "no session"));
    on_revert =
      (fun state message_id ->
        let script =
          hook_script "on_revert"
            (Printf.sprintf "state_v=%d message=%s" state.Tui_app.version
               (esc message_id))
            "error:Revert unavailable"
        in
        match unit_result script with
        | Error e -> Error e
        | Ok () ->
            Ok
              (match script with
               | "-" -> None
               | text -> Some text));
    on_copy_message =
      (fun state message_id ->
        hook_script "on_copy_message"
          (Printf.sprintf "state_v=%d message=%s" state.Tui_app.version
             (esc message_id))
          "1"
        = "1");
    on_plugin_action =
      (fun command ->
        let script = hook_script "on_plugin_action" (esc command) "none" in
        match unit_result script with
        | Error e -> Error e
        | Ok () ->
            if script = "none" then Ok None
            else
              Ok
                (Some
                   (List.map
                      (fun item ->
                        match String.split_on_char ':' item with
                        | [ name; status ] ->
                            { Tui_feature.name; status }
                        | _ -> { Tui_feature.name = item; status = "" })
                      (String.split_on_char ',' script))));
    on_plugin_command =
      (fun answer id input ->
        let script =
          hook_script "on_plugin_command"
            (esc id ^ ":" ^ opt_s input) "-"
        in
        if script = "-" then []
        else if String.length script >= 6
                && String.sub script 0 6 = "toast:"
        then [ String.sub script 6 (String.length script - 6) ]
        else
          let request = dialog_request_of_script script in
          let result = answer request in
          Twlog.logf "plugin.answer %s" (Json.to_string result);
          match Twlog.field script 16 with
          | "" -> []
          | toast -> [ toast ]);
    on_plugin_panel_close =
      (fun () -> ignore (hook_script "on_plugin_panel_close" "" "ok"));
    on_plugin_slots =
      (fun input ->
        let script =
          hook_script "on_plugin_slots"
            (Printf.sprintf "session=%s width=%d"
               (esc input.Tui_plugin_js.session_id)
               input.Tui_plugin_js.width)
            "-"
        in
        if script = "-" then ([], [])
        else
          let texts =
            if Twlog.field script 0 = "" then []
            else
              [ ( Twlog.field script 0, Twlog.field script 1,
                  Twlog.field script 2 ) ]
          in
          let events =
            List.filter_map
              (fun (i, make) ->
                if Twlog.field script i = "1" then Some (make ()) else None)
              [ (3, fun () -> Tui_plugin_js.Panel_focus);
                (4, fun () -> Tui_plugin_js.Panel_close) ]
            @ (match Twlog.field script 5 with
               | "" -> []
               | text ->
                   if String.length text >= 7
                      && String.sub text 0 7 = "toggle:"
                   then
                     [ Tui_plugin_js.Panel_toggle
                         (String.sub text 7 (String.length text - 7)) ]
                   else [])
          in
          (texts, events));
    on_diff_source =
      (fun state mode ->
        parse_diff_script
          (hook_script "on_diff_source"
             (Printf.sprintf "state_v=%d mode=%s" state.Tui_app.version
                (esc mode))
             "-"));
    on_diff_base =
      (fun state base ->
        parse_diff_script
          (hook_script "on_diff_base"
             (Printf.sprintf "state_v=%d base=%s" state.Tui_app.version
                (esc base))
             "-"));
    on_refresh_data =
      (fun () ->
        match hook_script "on_refresh_data" "" "-" with
        | "-" -> None
        | script -> Some (scripted_data script));
    on_startup_data =
      (fun () ->
        match hook_script "on_startup_data" "" "-" with
        | "-" -> None
        | script -> Some (scripted_data script));
    on_plugin_pending_dialogs =
      (fun answer ->
        let script = hook_script "on_plugin_pending_dialogs" "" "0" in
        if script = "0" then false
        else
          let request = dialog_request_of_script script in
          let result = answer request in
          Twlog.logf "plugin.answer %s" (Json.to_string result);
          true);
    on_turn_settled =
      (fun s ->
        ignore (hook_script "on_turn_settled" (esc s.Session.id) "ok"));
    on_pending_admit =
      (fun prompt ->
        ignore
          (hook_script "on_pending_admit"
             (esc prompt.Tui_app.text ^ ":" ^ esc prompt.Tui_app.delivery)
             "ok"));
    on_pending_update =
      (fun id text delivery ->
        ignore
          (hook_script "on_pending_update"
             (esc id ^ ":" ^ esc text ^ ":"
              ^ (match delivery with
                 | `Steer -> "steer"
                 | `Queue -> "queue"
                 | `Cancel -> "cancel"))
             "ok")) }

let data_fixture () =
  Tui_wiring.data_of
    ~plugin_commands:
      [ plugin_command_fixture ~id:"plug.cmd" ~title:"Plug" () ]
    ~settings_stored:(settings_fixture [])
    ~mcp_servers:[ { Tui_dialogs.name = "m1"; status = "connected" } ]
    ~usage_view:usage_view_fixture ~directory:proj
    ~catalog:catalog_fixture ~agents:agents_fixture
    ~store:(store_fixture ()) ()

let () =
  case "create_state" (fun () ->
      Model_preference.current :=
        { Model_preference.favorite = []; recent = [];
          variants = [ ("opencode/free-1", "high") ] };
      let data = data_fixture () in
      let session =
        session_fixture ~id:"s1" ~title:(Some "First") ~directory:proj
          ~history:[ Message.User { text = "hi"; id = "u1" } ]
          ()
      in
      let state =
        Tui_wiring.create_state ~width:100 ~height:30 ~agent:"plan"
          ~model:"free-1" ~provider:"opencode" ~directory:proj ~data
          session
      in
      out "state=%s" (Tui_app.state_s state);
      let state2 =
        Tui_wiring.create_state ~directory:proj ~data
          (session_fixture ~id:"new1" ~title:None ~directory:proj ())
      in
      out "state2=%s" (Tui_app.state_s state2);
      Tui_sidebar.stored_tabs :=
        [ { Tui_sidebar.session_id = "s1"; title = Some "Stored";
            draft = false } ];
      let state3 =
        Tui_wiring.create_state ~model:"missing" ~provider:"nope"
          ~variant:"low" ~color_enabled:false ~directory:proj ~data
          session
      in
      out "state3=%s" (Tui_app.state_s state3));
  case "refresh" (fun () ->
      let data = data_fixture () in
      let session =
        session_fixture ~id:"s1" ~title:(Some "First") ~directory:proj
          ~history:
            [ assistant ~id:"a1"
                ~tokens:(tokens 1000.0 500.0 0.0 0.0 0.0) ~cost:2.0
                () ]
          ()
      in
      let state =
        Tui_wiring.create_state ~width:100 ~height:30
          ~model:"free-1" ~provider:"opencode" ~directory:proj ~data
          session
      in
      let same = Tui_wiring.refresh_sidebar_usage state data in
      out "same_version=%d" same.Tui_app.version;
      session.Session.history <-
        [ assistant ~id:"a2"
            ~tokens:(tokens 3000.0 0.0 0.0 0.0 0.0) ~cost:3.5 () ];
      let changed = Tui_wiring.refresh_sidebar_usage state data in
      out "changed=%s" (Tui_app.state_s changed);
      let refreshed = Tui_wiring.refresh_data changed data in
      out "refreshed=%s" (Tui_app.state_s refreshed);
      let dialog_state =
        Tui_app.apply_patch refreshed "dialog" "models" "free"
      in
      let refreshed2 = Tui_wiring.refresh_data dialog_state data in
      out "refreshed2=%s" (Tui_app.state_s refreshed2);
      let panel_state =
        Tui_app.apply_patch refreshed "panel" "diff" "detail"
      in
      let refreshed3 = Tui_wiring.refresh_data panel_state data in
      out "refreshed3=%s" (Tui_app.state_s refreshed3));
  case "default_hooks" (fun () ->
      let hooks = Tui_wiring.default_hooks in
      let data = data_fixture () in
      let session =
        session_fixture ~id:"s1" ~title:None ~directory:proj ()
      in
      let state =
        Tui_wiring.create_state ~directory:proj ~data session
      in
      out "command=%s" (bool_s (hooks.on_command "anything"));
      out "restart=%s"
        (match hooks.on_service_restart () with
         | Ok () -> "ok" | Error e -> "error:" ^ esc e);
      out "activate=%s"
        (match hooks.on_activate_session state "s2" with
         | Some s -> esc s.Session.id | None -> "-");
      out "lookup=%s"
        (match hooks.on_session_lookup "s1" with
         | Some e -> Tui_dialog.session_entry_s e | None -> "-");
      out "worktree=%s"
        (match hooks.on_open_new_worktree "p1" None with
         | Ok s -> esc s.Session.id | Error e -> "error:" ^ esc e);
      out "fork=%s"
        (match hooks.on_fork state None with
         | Ok (s, _) -> esc s.Session.id | Error e -> "error:" ^ esc e);
      out "revert=%s"
        (match hooks.on_revert state "m1" with
         | Ok _ -> "ok" | Error e -> "error:" ^ esc e);
      out "plugin_action=%s"
        (match hooks.on_plugin_action "toggle:x" with
         | Ok None -> "none" | Ok (Some _) -> "some"
         | Error e -> "error:" ^ esc e);
      out "plugin_command=[%s]"
        (list_s (hooks.on_plugin_command (fun _ -> Json.Null) "x" None));
      out "diff=%s"
        (let files, detail = hooks.on_diff_source state "working" in
         string_of_int (List.length files) ^ ":" ^ opt_s detail);
      out "refresh=%s"
        (match hooks.on_refresh_data () with
         | Some _ -> "some" | None -> "-");
      out "pending_dialogs=%s"
        (bool_s (hooks.on_plugin_pending_dialogs (fun _ -> Json.Null)));
      Tui_app.messages_table :=
        [ { Tui_feature.id = "m1"; text = "copy me"; restored = None } ];
      out "copy=%s" (bool_s (hooks.on_copy_message state "m1"));
      out "copy_missing=%s" (bool_s (hooks.on_copy_message state "zz")))

let env_fixture store : Tui_data.env =
  { Tui_data.paths =
      { Tui_data.config_dir = config_dir; state_dir };
    store; directory = proj; deep = None }

let () =
  case "env_hooks_basic" (fun () ->
      let store = store_fixture () in
      let hooks = Tui_wiring.hooks_of_env (env_fixture store) in
      let data = data_fixture () in
      let session =
        session_fixture ~id:"s1" ~title:(Some "First") ~directory:proj
          ()
      in
      let state =
        Tui_wiring.create_state ~directory:proj ~data session
      in
      out "activate_same=%s"
        (match hooks.on_activate_session state "s1" with
         | Some s -> esc s.Session.id | None -> "-");
      out "activate_existing=%s"
        (match hooks.on_activate_session state "s2" with
         | Some s -> esc s.Session.id | None -> "-");
      out "activate_missing=%s"
        (match hooks.on_activate_session state "fresh" with
         | Some s -> esc s.Session.id | None -> "-");
      out "lookup=%s"
        (match hooks.on_session_lookup "s3" with
         | Some e -> Tui_dialog.session_entry_s e | None -> "-");
      out "lookup_missing=%s"
        (match hooks.on_session_lookup "zz" with
         | Some e -> Tui_dialog.session_entry_s e | None -> "-");
      out "open_session=%s"
        (match hooks.on_open_selected (Tui_screens.Open_session "s2") with
         | Some s -> esc s.Session.id | None -> "-");
      out "open_project=%s"
        (match hooks.on_open_selected (Tui_screens.Open_project "p1") with
         | Some s -> esc s.Session.id | None -> "-");
      hooks.on_session_pin_toggle "s1";
      out "pinned1=[%s]" (list_s (Tui_wiring.load_pinned ()));
      hooks.on_session_pin_toggle "s1";
      out "pinned2=[%s]" (list_s (Tui_wiring.load_pinned ()));
      hooks.on_session_all_projects false;
      out "all_projects=%s"
        (bool_s (Tui_wiring.load_session_all_projects ~tabs_scope:"global"));
      out "rename=%s"
        (match hooks.on_rename_submit "s1" "Renamed" with
         | Ok () -> "ok" | Error e -> "error:" ^ esc e);
      out "rename_missing=%s"
        (match hooks.on_rename_submit "zz" "Nope" with
         | Ok () -> "ok" | Error e -> "error:" ^ esc e);
      hooks.on_session_pin_toggle "s2";
      out "delete=%s"
        (match hooks.on_session_delete "s2" with
         | Ok () -> "ok" | Error e -> "error:" ^ esc e);
      out "pinned_after_delete=[%s]" (list_s (Tui_wiring.load_pinned ()));
      out "delete_missing=%s"
        (match hooks.on_session_delete "zz" with
         | Ok () -> "ok" | Error e -> "error:" ^ esc e);
      hooks.on_setting_changed "theme.name"
        (Tui_dialogs.SString "custom");
      hooks.on_setting_changed "unknown.id" (Tui_dialogs.SBool true);
      hooks.on_experiment_changed "exp1" true;
      Tui_data.stash_entries :=
        [ { Tui_screens.stash_id = "st1"; text = "stashed" } ];
      out "stash=%s" (opt_s (hooks.on_stash_selected "st1"));
      out "stash_missing=%s" (opt_s (hooks.on_stash_selected "zz"));
      hooks.on_stash_delete "st1";
      out "stash_after=%s" (opt_s (hooks.on_stash_selected "st1")));
  case "env_hooks_fork_revert_diff" (fun () ->
      let store = store_fixture () in
      let hooks = Tui_wiring.hooks_of_env (env_fixture store) in
      let data = data_fixture () in
      let session =
        session_fixture ~id:"s1" ~title:(Some "First") ~directory:proj
          ~history:[ Message.User { text = "hi"; id = "u1" } ]
          ()
      in
      let state =
        Tui_wiring.create_state ~directory:proj ~data session
      in
      Tui_app.messages_table :=
        [ { Tui_feature.id = "u1"; text = "hi";
            restored = Some "restored hi" } ];
      Session_deep.fork_result :=
        Ok
          (session_fixture ~id:"fork1" ~title:None ~directory:proj ());
      out "fork=%s"
        (match hooks.on_fork state (Some "u1") with
         | Ok (s, restored) -> esc s.Session.id ^ ":" ^ opt_s restored
         | Error e -> "error:" ^ esc e);
      Session_deep.fork_result := Error `Session_not_found;
      out "fork_notfound=%s"
        (match hooks.on_fork state None with
         | Ok (s, _) -> esc s.Session.id | Error e -> "error:" ^ esc e);
      out "revert=%s"
        (match hooks.on_revert state "u1" with
         | Ok restored -> opt_s restored
         | Error e -> "error:" ^ esc e);
      Tui_data.turn_files_result :=
        [ { Tui_feature.path = "a.txt"; additions = 1; deletions = 2 } ];
      Tui_data.diff_result :=
        ( [ { Tui_feature.path = "b.txt"; additions = 3; deletions = 4 } ],
          Some "detail" );
      let show_diff label (files, detail) =
        out "%s=[%s]:%s" label
          (String.concat ";" (List.map Tui_feature.diff_file_s files))
          (opt_s detail)
      in
      show_diff "diff_turn" (hooks.on_diff_source state "turn");
      show_diff "diff_working" (hooks.on_diff_source state "working");
      show_diff "diff_base" (hooks.on_diff_base state "main");
      show_diff "diff_base_weird" (hooks.on_diff_base state "weird"))

(* ---- run cases ---- *)
let run_case ~hooks ~data ~session =
  Tui_wiring.run ~directory:proj ~data ~hooks ~transport:"test"
    session

let () =
  (if Array.length Sys.argv > 1 && Sys.argv.(1) = "non_tty1" then
  case "run_non_tty" (fun () ->
      Tui_app.sessions_table :=
        [ session_fixture ~id:"s2" ~title:(Some "Second")
            ~directory:proj () ];
      Twlog.set_queue "submit"
        [ "0|||submit"; "0|||activate|s2"; "0|||command|help";
          "0|||continue"; "0|||exit" ];
      Twlog.set_queue "drive" [ "settle" ];
      let code =
        run_case ~hooks:(scripted_hooks ()) ~data:(data_fixture ())
          ~session:
            (session_fixture ~id:"s1" ~title:None ~directory:proj ())
      in
      out "code=%d" code));
  (if Array.length Sys.argv > 1 && Sys.argv.(1) = "non_tty2" then
  case "run_non_tty_eof" (fun () ->
      let code =
        run_case ~hooks:Tui_wiring.default_hooks
          ~data:Tui_wiring.empty_data
          ~session:
            (session_fixture ~id:"s1" ~title:None ~directory:proj ())
      in
      out "code=%d" code));
  (if Array.length Sys.argv <= 1 then
  case "run_tty_exit" (fun () ->
      Twlog.set_flag "isatty" true;
      Logging.recent_items := [ "boot line" ];
      Twlog.set_queue "reader" [ "key:char:120" ];
      Twlog.set_queue "step" [ "0|||exit" ];
      let code =
        run_case ~hooks:(scripted_hooks ()) ~data:(data_fixture ())
          ~session:
            (session_fixture ~id:"s1" ~title:(Some "First")
               ~directory:proj ())
      in
      out "code=%d" code));
  (if Array.length Sys.argv <= 1 then
  case "run_tty_idle_end" (fun () ->
      Twlog.set_flag "isatty" true;
      Twlog.set_queue "reader" [ "none"; "end" ];
      Twlog.set_queue "step" [ "0|||exit" ];
      Twlog.set_queue "tick" [ "0" ];
      let code =
        run_case ~hooks:(scripted_hooks ()) ~data:(data_fixture ())
          ~session:
            (session_fixture ~id:"s1" ~title:None ~directory:proj ())
      in
      out "code=%d" code))
