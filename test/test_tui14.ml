(* Batch21 tui14: OCaml TUI plugin slash/palette in the command table,
   session.tps toggle, onboarding dismissed persistence, tabs
   scope global, Personal workspace provider label. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let plugin_command : Tui_plugin_js.command =
  {
    key = "test.hello";
    id = Some "test.hello";
    title = Some "Hello plugin";
    description = Some "Say hello";
    group = Some "Plugin";
    slash_name = Some "hello";
    slash_aliases = [ "hi" ];
    slash_arguments = true;
    bind = Some "ctrl+shift+h";
    palette = true;
    suggested = true;
    bind_disabled = false;
    enabled = true;
    layer_mode = "base";
    layer_priority = 0;
    layer_enabled = true;
    layer_target = None;
    layer_target_active = true;
  }

let () =
  (* --- palette + slash completion carry the plugin command --- *)
  let palette = Tui_wiring.palette_commands [ plugin_command ] in
  assert (
    List.exists
      (fun (c : Tui_dialog.command) ->
        c.id = "test.hello" && c.title = "Hello plugin"
        && c.group = "Plugin" && c.palette && c.suggested
        && c.shortcut = "ctrl+shift+h")
      palette);
  let candidates =
    Tui_wiring.candidates_of ~plugin_commands:[ plugin_command ]
      ~directory:"/tmp" ~agents:[] ~commands:palette ()
  in
  let hello =
    List.find
      (fun (o : Tui_input.completion_option) -> o.value = "hello")
      candidates.commands
  in
  assert (hello.command_id = Some "test.hello");
  assert (hello.aliases = [ "hi" ]);
  assert hello.takes_arguments;
  assert (hello.description = Some "Say hello");
  (* typed slash with arguments dispatches to the plugin,
     raw arguments preserved; alias works too *)
  let session = Session.create_new ~title:"T" () in
  ignore (Session.add_message session (Message.user "hi"));
  let tui =
    Tui.create ~model:"m" ~provider:"opencode"
      ~model_label:"Muse Ember 1.1 Free"
      ~provider_label:"Personal / OpenCode" ~variant:"high"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  assert (
    contains (Tui.metadata_line tui)
      "Muse Ember 1.1 Free Personal / OpenCode · high");
  let state =
    Tui_app.create ~width:120 ~height:40 ~candidates ~commands:palette
      tui
  in
  let _, action = Tui_app.submit_prompt state "/hello brave world" in
  assert (action = Tui_app.Command "plugin.command:test.hello\nbrave world");
  let _, action = Tui_app.submit_prompt state "/hi there" in
  assert (action = Tui_app.Command "plugin.command:test.hello\nthere");
  (* palette selection / bind dispatch the same command *)
  let _, action = Tui_app.dispatch_command state "test.hello" in
  assert (action = Tui_app.Command "plugin.command:test.hello");
  (* --- session.tps: footer tok/s only when enabled --- *)
  let model : Message.model_ref =
    { providerID = "mock"; id = "mock-1"; variant = None }
  in
  let tokens : Message.tokens =
    {
      input = 100.;
      output = 10.;
      reasoning = 0.;
      cache_read = 0.;
      cache_write = 0.;
    }
  in
  let assistant =
    Message.assistant ~finish:"stop" ~agent:"build" ~model ~tokens
      ~time_created:1_100L ~time_first_token:1_200L
      ~time_streamed:1_300L ~time_completed:1_429L
      [ Message.Text { text = "ok"; native = None } ]
  in
  let history = [ Message.user "hi"; assistant ] in
  let on =
    Tui_message.render_messages ~color:false ~tps:true ~width:80 history
    |> String.concat "\n"
  in
  assert (contains on "tok/s");
  let off =
    Tui_message.render_messages ~color:false ~tps:false ~width:80 history
    |> String.concat "\n"
  in
  assert (not (contains off "tok/s"));
  assert (contains off "429ms" || contains off "Build");
  (* --- tabs scope global vs cwd --- *)
  let dir = Filename.temp_file "tui14-tabs" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let path = Filename.concat dir "tabs.json" in
  Tui_sidebar.save_stored_tabs ~path ~scope:"cwd" ~directory:"/a"
    [ Tui_sidebar.make_tab ~title:"A" "ses_a" ];
  Tui_sidebar.save_stored_tabs ~path ~scope:"global" ~directory:"/b"
    [ Tui_sidebar.make_tab ~title:"G" "ses_g" ];
  let ids tabs =
    List.map (fun (t : Tui_sidebar.tab) -> t.session_id) tabs
  in
  assert (
    ids (Tui_sidebar.load_stored_tabs ~path ~scope:"global"
           ~directory:"/b" ())
    = [ "ses_g" ]);
  assert (
    ids (Tui_sidebar.load_stored_tabs ~path ~scope:"global"
           ~directory:"/elsewhere" ())
    = [ "ses_g" ]);
  assert (
    ids (Tui_sidebar.load_stored_tabs ~path ~scope:"cwd" ~directory:"/a" ())
    = [ "ses_a" ]);
  assert (
    Tui_sidebar.load_stored_tabs ~path ~scope:"cwd" ~directory:"/b" ()
    = []);
  (* --- onboarding dismissed persistence + card ✕ --- *)
  let onboarding_path = Filename.concat dir "getting-started.json" in
  assert (not (Tui_sidebar.onboarding_dismissed ~path:onboarding_path ()));
  Tui_sidebar.dismiss_onboarding ~path:onboarding_path ();
  assert (Tui_sidebar.onboarding_dismissed ~path:onboarding_path ());
  let sidebar =
    Tui_sidebar.create_sidebar ~title:"T" ~onboarding:true
      ~directory:"~/proj" ~color_enabled:false ()
  in
  let card =
    Tui_sidebar.render_sidebar ~height:30 sidebar |> String.concat "\n"
  in
  assert (contains card "Getting started");
  assert (contains card "✕");
  assert (contains card "Connect provider");
  (* --- Personal workspace label feeding --- *)
  let catalog : Models_catalog.catalog =
    [
      {
        Models_catalog.provider =
          {
            (Models_catalog.empty_provider "opencode") with
            name = "OpenCode";
          };
        models =
          [
            {
              (Models_catalog.empty_model "opencode"
                 "muse-ember-1.1-free") with
              name = "Muse Ember 1.1 Free";
              enabled = true;
              type_ = "chat";
            };
          ];
        environment = [];
      };
    ]
  in
  let entries =
    Tui_wiring.models_of_catalog ~workspace_name:"Personal" catalog
  in
  assert (
    List.exists
      (fun (e : Tui_dialog.model_entry) ->
        e.provider_name = "Personal / OpenCode")
      entries);
  let entries = Tui_wiring.models_of_catalog catalog in
  assert (
    List.exists
      (fun (e : Tui_dialog.model_entry) -> e.provider_name = "OpenCode")
      entries);
  print_endline "test_tui14 ok"
