open Ocaml_opencode_lib

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "ocaml" (* OCaml TUI plugins only; no JS host *)

(* Compile an OCaml TUI plugin fixture (NDJSON protocol, see
   docs/PLUGIN-OCAML.md) into [dir]/tui, as a plugin author
   would; JS TUI plugins are no longer supported. *)
let compile_tui_plugin dir source =
  let rec find_repo path depth =
    if Sys.file_exists (Filename.concat path "lib/json.ml") then path
    else if depth = 0 then failwith "repo root not found"
    else find_repo (Filename.dirname path) (depth - 1)
  in
  let repo = find_repo (Sys.getcwd ()) 6 in
  let oc = open_out (Filename.concat dir "fixture.ml") in
  output_string oc source;
  close_out oc;
  let command =
    Printf.sprintf
      "cp %s %s && cd %s && ocamlopt -thread -o tui unix.cmxa threads.cmxa json.ml fixture.ml"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote dir) (Filename.quote dir)
  in
  if Sys.command command <> 0 then failwith "compile tui plugin fixture"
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
  (* 2.6.3 pin: committing the drag activates ses_1, and the
     active tab always sits first, overriding the drop position. *)
  assert (
    List.map
      (fun (t : Tui_sidebar.tab) -> t.session_id)
      state.Tui_app.tabs.Tui_sidebar.tabs
    = [ "ses_1"; "ses_2"; "ses_3" ]);
  assert (state.Tui_app.tab_dragging = None);
  assert (state.Tui_app.tabs.Tui_sidebar.active = "ses_1");
  (* OCaml TUI plugin真加载: ready captures commands/toast/slot,
     dispatch runs in the plugin, deactivate cleanup *)
  let dir = Filename.temp_file "tui-plugin" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  compile_tui_plugin dir {|
let emit json =
  print_string (Json.to_string json ^ "\n");
  flush stdout

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let str_field name json =
  match field name json with Some (Json.String s) -> s | _ -> ""

let read_json () =
  match Json.parse (input_line stdin) with
  | Ok json -> json
  | Error _ -> Json.Null

let toast message = Json.Object [ ("message", Json.String message) ]

let command =
  Json.Object
    [
      ("key", Json.String "test.hello");
      ("id", Json.String "test.hello");
      ("title", Json.String "Hello");
      ("palette", Json.Bool true);
      ("slash", Json.String "hello");
      ("aliases", Json.Array [ Json.String "hi" ]);
    ]

let () =
  emit
    (Json.Object
       [
         ("type", Json.String "ready");
         ("id", Json.String "test-plugin");
         ("commands", Json.Array [ command ]);
         ("bindings", Json.Array []);
         ("modes", Json.Array []);
         ("toasts", Json.Array [ toast "hello from plugin" ]);
         ("slots", Json.Array [ Json.String "append:sidebar.content" ]);
         ("slotTexts", Json.Array []);
         ("pages", Json.Array []);
       ]);
  let rec loop () =
    let msg = read_json () in
    match str_field "type" msg with
    | "dispatch" ->
        emit
          (Json.Object
             [
               ("type", Json.String "result");
               ( "toasts",
                 Json.Array [ toast ("ran:" ^ str_field "input" msg) ] );
               ("slotTexts", Json.Array []);
             ]);
        loop ()
    | "slot_render" ->
        emit
          (Json.Object
             [
               ("type", Json.String "slot_texts_result");
               ("slotTexts", Json.Array []);
               ("toasts", Json.Array []);
             ]);
        loop ()
    | "cleanup" ->
        emit
          (Json.Object
             [
               ("type", Json.String "cleaned");
               ("toasts", Json.Array [ toast "cleaned" ]);
             ])
    | _ -> loop ()
  in
  loop ()
|};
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
