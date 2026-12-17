(* Batch25 tui18: sidebar fold persistence + MCP row click +
   scrollbox, session.panel slot composition into the opened
   panel, dialog centered/clear, bind leader timeout/cancel/
   suffix keys. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let mcp name status : Tui_sidebar.mcp_server = { name; status }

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
  (* --- sidebar fold persistence (storage.store view) --- *)
  let dir = Filename.temp_file "tui18" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let mcp_path = Filename.concat dir "plugin.opencode.sidebar.mcp.view.json" in
  assert (Tui_sidebar.load_mcp_open ~path:mcp_path ());
  Tui_sidebar.save_mcp_open ~path:mcp_path false;
  assert (not (Tui_sidebar.load_mcp_open ~path:mcp_path ()));
  Tui_sidebar.save_mcp_open ~path:mcp_path true;
  assert (Tui_sidebar.load_mcp_open ~path:mcp_path ());
  let todo_path =
    Filename.concat dir "plugin.opencode.sidebar.todo.view.json"
  in
  Tui_sidebar.save_todo_open ~path:todo_path false;
  assert (not (Tui_sidebar.load_todo_open ~path:todo_path ()));
  (* toggle only above 2 rows (header onMouseDown guard) *)
  let two =
    Tui_sidebar.create_sidebar ~color_enabled:false
      ~mcp:[ mcp "a" Connected; mcp "b" Connected ] ()
  in
  assert ((Tui_sidebar.toggle_mcp two).mcp_open);
  let three =
    Tui_sidebar.create_sidebar ~color_enabled:false
      ~mcp:
        [ mcp "a" Connected; mcp "b" Failed; mcp "c" Connected ]
      ()
  in
  assert (not (Tui_sidebar.toggle_mcp three).mcp_open);

  (* --- sidebar scrollbox + hit testing --- *)
  let many_todos =
    List.init 30 (fun i ->
        {
          Tui_sidebar.content = Printf.sprintf "task-%02d" i;
          status = Tui_sidebar.Pending;
        })
  in
  let sidebar =
    Tui_sidebar.create_sidebar ~color_enabled:false ~title:"S"
      ~mcp:
        [ mcp "alpha" Connected; mcp "beta" Failed; mcp "gamma" Connected ]
      ~todos:many_todos ~directory:"~/proj:main" ()
  in
  let lines =
    Tui_sidebar.render_sidebar ~color:false ~width:42 ~height:20 sidebar
  in
  assert (List.length lines = 20);
  assert (contains (String.concat "\n" lines) "█");
  (* header row: head 3 + MCP header at body row 0 *)
  (match Tui_sidebar.sidebar_hit ~width:42 ~height:20 sidebar ~x:3 ~y:3 with
   | Tui_sidebar.Hit_mcp_header -> ()
   | Tui_sidebar.Hit_todo_header -> failwith "todo header"
   | Tui_sidebar.Hit_mcp_row name -> failwith ("row " ^ name)
   | Tui_sidebar.Hit_none -> failwith "hit none");
  assert (
    Tui_sidebar.sidebar_hit ~width:42 ~height:20 sidebar ~x:3 ~y:4
    = Tui_sidebar.Hit_mcp_row "alpha");
  assert (
    Tui_sidebar.sidebar_hit ~width:42 ~height:20 sidebar ~x:3 ~y:5
    = Tui_sidebar.Hit_mcp_row "beta");
  (* wheel scroll moves the window, clamped at the end *)
  let scrolled =
    Tui_sidebar.scroll_sidebar ~body_height:12 ~delta:100 sidebar
  in
  assert (scrolled.scroll > 0);
  let lines =
    Tui_sidebar.render_sidebar ~color:false ~width:42 ~height:20 scrolled
  in
  assert (contains (String.concat "\n" lines) "task-29");
  assert (not (contains (String.concat "\n" lines) "alpha"));

  (* --- dialog centered (ui/dialog.tsx justifyContent center) --- *)
  let dialog =
    Tui_dialog.create ~color_enabled:false ~kind:Tui_dialog.Commands
      ~title:"T" ~title_placeholder:"" ~render_filter:false
      ~hide_list:true ~buttons:[ "ok" ] ~centered:true []
  in
  let lay = Tui_dialog.layout ~width:100 ~height:40 dialog in
  let plain =
    Tui_dialog.create ~color_enabled:false ~kind:Tui_dialog.Commands
      ~title:"T" ~title_placeholder:"" ~render_filter:false
      ~hide_list:true ~buttons:[ "ok" ] []
  in
  let plain_lay = Tui_dialog.layout ~width:100 ~height:40 plain in
  assert (plain_lay.box_y = 10);
  assert (lay.box_y = (40 - lay.box_height) / 2);
  assert (lay.box_y > plain_lay.box_y);
  let rendered =
    Tui_dialog.render_lines ~color:false ~width:100 ~height:40 dialog
  in
  assert (List.length rendered = 40);
  assert (contains (List.nth rendered lay.box_y) "" );

  (* --- app: MCP row click, panel slot, leader --- *)
  let session = Session.create_new ~title:"Panel" () in
  ignore
    (Session.add_message session
       (Message.User
          {
            base =
              { id = "msg_u"; metadata = None; time_created = 1_000L };
            text = "hi";
            files = None;
            agents = None;
            skills = None;
          }));
  let tui =
    Tui.create ~model:"mock-1" ~provider:"mock" ~model_label:"Mock"
      ~provider_label:"MockProv" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let mcp_servers : Tui_dialogs.mcp_server list =
    [
      { name = "alpha"; status = "connected"; error = None; integration_id = None };
      {
        name = "beta";
        status = "failed";
        error = Some "boom";
        integration_id = None;
      };
      { name = "gamma"; status = "connected"; error = None; integration_id = None };
    ]
  in
  let state =
    Tui_app.create ~width:200 ~height:40 ~sidebar ~mcp_servers tui
  in
  let layout = Tui_app.layout_of ~width:200 state in
  assert (layout.sidebar_width = 42);
  let sidebar_x = layout.tabs_width + layout.content_width in
  let click state x y =
    let state, _ =
      Tui_app.step_term_event state (`Mouse (`Press `Left, (x, y), []))
    in
    Tui_app.step_term_event state (`Mouse (`Release, (x, y), []))
  in
  (* header click folds + persists via action *)
  let state, action = click state (sidebar_x + 3) 4 in
  assert (not state.sidebar.mcp_open);
  assert (action = Tui_app.Sidebar_mcp_open_changed false);
  let state, action = click state (sidebar_x + 3) 4 in
  assert (state.sidebar.mcp_open);
  assert (action = Tui_app.Sidebar_mcp_open_changed true);
  (* MCP row click opens DialogMcp focused on the row *)
  let state, _ = click state (sidebar_x + 3) 5 in
  (match state.dialog with
   | Some (Tui_app.Mcps, dialog) -> assert (dialog.selected = 0)
   | _ -> failwith "mcp dialog not open");
  (* failed row opens error detail panel *)
  let state =
    Tui_app.create ~width:200 ~height:40 ~sidebar ~mcp_servers tui
  in
  let state, _ = click state (sidebar_x + 3) 6 in
  (match state.panel with
   | Some (Tui_app.Mcp_detail, _) -> ()
   | _ -> failwith "mcp detail not open");

  (* session.panel claims compose into the opened right pane,
     not inline above the prompt *)
  let screens =
    {
      Tui_screens.default_data with
      plugin_slot_texts =
        [ ("append", "session.panel", "PANEL-BODY") ];
      plugin_panel = Some ("plug", "main", "panel");
    }
  in
  let state =
    Tui_app.create ~width:200 ~height:40 ~sidebar ~screens tui
  in
  let layout = Tui_app.layout_of ~width:200 state in
  assert (layout.sidebar_width > 42);
  let lines =
    Tui_app.render_lines ~color:false ~width:200 ~height:40 state
  in
  assert (List.length lines = 40);
  assert (contains (String.concat "\n" lines) "PANEL-BODY");
  (* sidebar toggle closes the plugin panel *)
  let state, action =
    Tui_app.dispatch_command state "session.sidebar.toggle"
  in
  assert (state.screens.plugin_panel = None);
  assert (action = Tui_app.Plugin_panel_close);
  (* pane focus commands *)
  let screens =
    { screens with plugin_panel = Some ("plug", "main", "fullscreen") }
  in
  let state =
    Tui_app.create ~width:200 ~height:40 ~sidebar ~screens tui
  in
  let layout = Tui_app.layout_of ~width:200 state in
  assert (layout.content_width <= 1);
  let state, _ = Tui_app.dispatch_command state "pane.focus.right" in
  assert state.plugin_panel_focused;
  let state, _ = Tui_app.dispatch_command state "pane.focus.left" in
  assert (not state.plugin_panel_focused);

  (* --- leader: suffix arrows, escape cancel, timeout --- *)
  let state = Tui_app.create ~width:120 ~height:40 ~sidebar tui in
  let now = Unix.gettimeofday () in
  let state, _ =
    Tui_app.step_term_event ~now state (`Key (`ASCII 'x', [ `Ctrl ]))
  in
  assert (Tui_app.leader_pending state);
  (* leader+left = pane.focus.left (no text suffix) *)
  let screens =
    {
      Tui_screens.default_data with
      plugin_panel = Some ("plug", "main", "panel");
    }
  in
  let state =
    Tui_app.create ~width:200 ~height:40 ~sidebar ~screens tui
  in
  let state, _ = Tui_app.dispatch_command state "pane.focus.right" in
  assert state.plugin_panel_focused;
  let state, _ =
    Tui_app.step_term_event ~now state (`Key (`ASCII 'x', [ `Ctrl ]))
  in
  let state, _ =
    Tui_app.step_term_event ~now state (`Key (`Arrow `Left, []))
  in
  assert (not state.plugin_panel_focused);
  assert (not (Tui_app.leader_pending state));
  (* escape cancels, next key types normally *)
  let state, _ =
    Tui_app.step_term_event ~now state (`Key (`ASCII 'x', [ `Ctrl ]))
  in
  let state, _ =
    Tui_app.step_term_event ~now state (`Key (`Escape, []))
  in
  assert (not (Tui_app.leader_pending state));
  assert (state.input.text = "");
  (* timeout: tick past deadline clears; late key is not a command *)
  let state, _ =
    Tui_app.step_term_event ~now state (`Key (`ASCII 'x', [ `Ctrl ]))
  in
  assert (Tui_app.leader_pending state);
  let state = Tui_app.tick ~now:(now +. 3.) state in
  assert (not (Tui_app.leader_pending state));
  let state, _ =
    Tui_app.step_term_event ~now:(now +. 3.) state
      (`Key (`ASCII 'b', []))
  in
  assert (state.input.text = "b");

  (* --- OCaml plugin: dialog clear/set live, panel open/close --- *)
  let plugin_dir = Filename.temp_file "tui18-plugin" "" in
  Sys.remove plugin_dir;
  Unix.mkdir plugin_dir 0o755;
  compile_tui_plugin plugin_dir {|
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

let () =
  emit
    (Json.Object
       [
         ("type", Json.String "ready");
         ("id", Json.String "test.tui18");
         ( "commands",
           Json.Array
             [
               Json.Object
                 [
                   ("key", Json.String "test.clear");
                   ("id", Json.String "test.clear");
                   ("title", Json.String "Clear");
                 ];
               Json.Object
                 [
                   ("key", Json.String "test.close-panel");
                   ("id", Json.String "test.close-panel");
                   ("title", Json.String "ClosePanel");
                 ];
             ] );
         ("bindings", Json.Array []);
         ("modes", Json.Array []);
         ("toasts", Json.Array []);
         ("slots", Json.Array []);
         ("slotTexts", Json.Array []);
         ("pages", Json.Array []);
       ]);
  let rec loop () =
    let msg = read_json () in
    match str_field "type" msg with
    | "dispatch" when str_field "id" msg = "test.clear" ->
        emit
          (Json.Object
             [
               ("type", Json.String "dialog");
               ("seq", Json.Number "1");
               ("kind", Json.String "confirm");
               ("title", Json.String "Sure?");
             ]);
        Unix.sleepf 0.05;
        emit
          (Json.Object
             [
               ("type", Json.String "dialog_set");
               ("size", Json.String "xlarge");
               ("centered", Json.Bool true);
             ]);
        Unix.sleepf 0.05;
        emit (Json.Object [ ("type", Json.String "dialog_clear") ]);
        let answer =
          match field "value" (read_json ()) with
          | Some (Json.Bool b) -> string_of_bool b
          | _ -> "undefined"
        in
        emit
          (Json.Object
             [
               ("type", Json.String "panel_open");
               ("name", Json.String "main");
               ("presentation", Json.String "fullscreen");
             ]);
        emit
          (Json.Object
             [
               ("type", Json.String "result");
               ( "toasts",
                 Json.Array
                   [ toast ("answer=" ^ answer); toast "panel=true:main" ] );
               ("slotTexts", Json.Array []);
             ]);
        loop ()
    | "dispatch" ->
        emit (Json.Object [ ("type", Json.String "panel_close") ]);
        emit
          (Json.Object
             [
               ("type", Json.String "result");
               ("toasts", Json.Array []);
               ("slotTexts", Json.Array []);
             ]);
        loop ()
    | "cleanup" ->
        emit
          (Json.Object
             [ ("type", Json.String "cleaned"); ("toasts", Json.Array []) ])
    | _ -> loop ()
  in
  loop ()
|};
  (match Tui_plugin_js.load plugin_dir with
   | Error message -> failwith ("plugin load: " ^ message)
   | Ok loaded ->
       let on_dialog (request : Tui_plugin_js.dialog_request) =
         assert (request.kind = "confirm");
         (* poll like the wiring loop: set lands, then clear *)
         let rec poll seen_set =
           match request.clear_poll () with
           | `Set (size, centered) ->
               assert (size = "xlarge" && centered);
               poll true
           | `Clear ->
               assert seen_set;
               Json.Null
           | `None ->
               Unix.sleepf 0.01;
               poll seen_set
         in
         poll false
       in
       (match
          Tui_plugin_js.dispatch ~on_dialog loaded ~id:"test.clear" ()
        with
        | Error message -> failwith ("dispatch: " ^ message)
        | Ok toasts ->
            assert (
              List.exists
                (fun (t : Tui_plugin_js.toast) ->
                  t.message = "answer=undefined")
                toasts);
            assert (
              List.exists
                (fun (t : Tui_plugin_js.toast) ->
                  t.message = "panel=true:main")
                toasts));
       assert (loaded.panel_state = Some ("main", "fullscreen"));
       (match
          Tui_plugin_js.dispatch loaded ~id:"test.close-panel" ()
        with
        | Error message -> failwith ("dispatch: " ^ message)
        | Ok _ -> ());
       assert (loaded.panel_state = None);
       Tui_plugin_js.deactivate loaded);
  print_endline "test_tui18 ok"
