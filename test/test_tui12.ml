open Ocaml_opencode_lib

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "legacy" (* JS host coverage; product default is OCaml-only *)
let () =
  (* knight-rider: 40ms frames, bidirectional with holds *)
  assert (Tui_message.knight_rider_position 0 = (0, true));
  assert (Tui_message.knight_rider_position 7 = (7, true));
  assert (Tui_message.knight_rider_position 16 = (7, true));
  assert (Tui_message.knight_rider_position 17 = (6, false));
  assert (Tui_message.knight_rider_position 23 = (0, false));
  assert (Tui_message.knight_rider_position 53 = (0, false));
  assert (Tui_message.knight_rider_position 54 = (0, true));
  let frame0 = Tui_message.knight_rider_line ~color:false ~frame:0 () in
  let frame1 = Tui_message.knight_rider_line ~color:false ~frame:1 () in
  assert (frame0 <> frame1);
  (* upsell prompt-restore decision *)
  let store : Tui_screens.go_upsell_store =
    { last_seen_at = None; dont_show = false }
  in
  let decide ~error_type ~input_empty ~dialog_open store =
    Tui_screens.limit_restore_decision ~error_type ~input_empty
      ~mode_normal:true ~dialog_open ~now_ms:1_000_000. store
  in
  assert (
    decide ~error_type:"provider.free-limit" ~input_empty:true
      ~dialog_open:false store
    = Tui_screens.Restore_and_offer);
  assert (
    decide ~error_type:"provider.free-limit" ~input_empty:true
      ~dialog_open:true store
    = Tui_screens.Restore_only);
  assert (
    decide ~error_type:"provider.go-limit" ~input_empty:true
      ~dialog_open:false store
    = Tui_screens.Restore_only);
  assert (
    decide ~error_type:"provider.go-access" ~input_empty:true
      ~dialog_open:false store
    = Tui_screens.Restore_only);
  assert (
    decide ~error_type:"provider.free-limit" ~input_empty:false
      ~dialog_open:false store
    = Tui_screens.Skip);
  assert (
    decide ~error_type:"provider.other" ~input_empty:true
      ~dialog_open:false store
    = Tui_screens.Skip);
  assert (
    decide ~error_type:"provider.free-limit" ~input_empty:true
      ~dialog_open:false
      { store with dont_show = true }
    = Tui_screens.Restore_only);
  assert (
    decide ~error_type:"provider.free-limit" ~input_empty:true
      ~dialog_open:false
      { store with last_seen_at = Some 999_000. }
    = Tui_screens.Restore_only);
  (* tab drag: press, drag preview, release moves + selects *)
  let session = Session.create_new ~title:"One" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test" ~directory:"/tmp/proj"
      session
  in
  let tabs =
    Tui_sidebar.create_tabs ~color_enabled:false
      [
        Tui_sidebar.make_tab ~title:"One" "ses_1";
        Tui_sidebar.make_tab ~title:"Two" "ses_2";
        Tui_sidebar.make_tab ~title:"Three" "ses_3";
      ]
      "ses_1"
  in
  let state = Tui_app.create ~width:120 ~height:40 ~tabs tui in
  (* cell width = min 32 ((120-3)/3=39) = 32 *)
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Press `Left, (5, 0), []))
  in
  assert (state.Tui_app.tab_dragging = Some "ses_1");
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Drag, (70, 0), []))
  in
  assert state.Tui_app.tab_did_drag;
  assert (state.Tui_app.tab_preview = Some ("ses_1", 2));
  (* preview renders reordered, committed order unchanged *)
  assert (
    List.map
      (fun (t : Tui_sidebar.tab) -> t.session_id)
      state.Tui_app.tabs.Tui_sidebar.tabs
    = [ "ses_1"; "ses_2"; "ses_3" ]);
  let state, action =
    Tui_app.step_term_event state (`Mouse (`Release, (70, 0), []))
  in
  assert (action = Tui_app.Activate_session "ses_1");
  assert (
    List.map
      (fun (t : Tui_sidebar.tab) -> t.session_id)
      state.Tui_app.tabs.Tui_sidebar.tabs
    = [ "ses_2"; "ses_3"; "ses_1" ]);
  assert (state.Tui_app.tab_dragging = None);
  assert (state.Tui_app.tabs.Tui_sidebar.active = "ses_1");
  (* JS TUI plugin真加载: setup captures commands/toast/slot,
     dispatch runs in host, deactivate cleanup *)
  let dir = Filename.temp_file "tui-plugin" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let entry = Filename.concat dir "index.mjs" in
  let oc = open_out entry in
  output_string oc
    {|
export default {
  id: "test-plugin",
  setup(context) {
    context.ui.toast.show({ message: "hello from plugin" });
    context.ui.slot({ append: "sidebar.content", render: () => null });
    context.keymap.layer(() => ({
      commands: [{
        id: "test.hello",
        title: "Hello",
        palette: true,
        slash: { name: "hello", aliases: ["hi"] },
        run: (input) => context.ui.toast.show({ message: "ran:" + (input || "") }),
      }],
    }));
    return () => context.ui.toast.show({ message: "cleaned" });
  },
};
|};
  close_out oc;
  (match Tui_plugin_js.load dir with
   | Error message -> failwith ("plugin load: " ^ message)
   | Ok loaded ->
       assert (loaded.Tui_plugin_js.plugin_id = "test-plugin");
       assert (List.length loaded.commands = 1);
       let cmd = List.hd loaded.commands in
       assert (cmd.id = Some "test.hello");
       assert (cmd.slash_name = Some "hello");
       assert (cmd.slash_aliases = [ "hi" ]);
       assert cmd.palette;
       assert (
         List.exists
           (fun (t : Tui_plugin_js.toast) ->
             t.message = "hello from plugin")
           loaded.toasts);
       assert (loaded.slots = [ "append:sidebar.content" ]);
       (match
          Tui_plugin_js.dispatch loaded ~id:"hello" ~input:"world" ()
        with
        | Error message -> failwith ("dispatch: " ^ message)
        | Ok toasts ->
            assert (
              List.exists
                (fun (t : Tui_plugin_js.toast) -> t.message = "ran:world")
                toasts));
       Tui_plugin_js.deactivate loaded;
       assert (not loaded.alive));
  print_endline "test_tui12 ok"
