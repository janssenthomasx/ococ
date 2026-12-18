open Ocaml_opencode_lib

(* opencode 2.6.1 changelog audit A (TUI): same-class bugs in the
   v2.5.1 replica. *)

let check name cond = if not cond then failwith ("check failed: " ^ name)

let () =
  (* 6/7: non-ASCII composer editing is grapheme-wise.
     e + combining acute, ZWJ family emoji, regional flag, CJK. *)
  let input = Tui_input.create ~width:40 () in
  let input, _ = Tui_input.step input (Tui_input.Char "e\u{301}") in
  let input, _ = Tui_input.step input (Tui_input.Char "\u{4e2d}\u{6587}") in
  check "cjk insert" (input.Tui_input.text = "e\u{301}\u{4e2d}\u{6587}");
  let input, _ = Tui_input.step input Tui_input.Backspace in
  check "backspace cjk" (input.Tui_input.text = "e\u{301}\u{4e2d}");
  let input, _ = Tui_input.step input Tui_input.Backspace in
  let input, _ = Tui_input.step input Tui_input.Backspace in
  check "backspace combining cluster whole" (input.Tui_input.text = "");
  let family = "\u{1f468}\u{200d}\u{1f469}\u{200d}\u{1f467}" in
  let input, _ = Tui_input.step input (Tui_input.Char family) in
  let input, _ = Tui_input.step input (Tui_input.Char "\u{1f1e8}\u{1f1f3}") in
  let input, _ = Tui_input.step input Tui_input.Left in
  check "left over flag whole"
    (input.Tui_input.cursor = String.length family);
  let input, _ = Tui_input.step input Tui_input.Left in
  check "left over zwj family whole" (input.Tui_input.cursor = 0);
  let input, _ = Tui_input.step input Tui_input.Delete in
  check "delete zwj family whole"
    (input.Tui_input.text = "\u{1f1e8}\u{1f1f3}");
  (* dialog filter backspace likewise *)
  check "dialog drop grapheme"
    (Tui_dialog.drop_last_char ("a" ^ family) = "a");
  check "form drop grapheme"
    (Form_present.drop_last ("a" ^ family) = "a");

  (* 4: Ctrl+N/Ctrl+P navigate dialogs (palette/settings/jump all
     share Tui_dialog.step_bound with dialog.select defaults) *)
  let dialog = Tui_dialog.command_palette ~color_enabled:false () in
  let bindings = Tui_keybind.resolve (Json.Object []) in
  let dialog, _ =
    Tui_dialog.step_bound bindings (Some "ctrl+n") dialog
      Tui_dialog.Ctrl_n
  in
  check "ctrl+n moves" (dialog.Tui_dialog.selected = 1);
  let dialog, _ =
    Tui_dialog.step_bound bindings (Some "ctrl+p") dialog
      Tui_dialog.Ctrl_p
  in
  check "ctrl+p moves back" (dialog.Tui_dialog.selected = 0);

  (* app state for mouse/copy scenarios *)
  let session = Session.create_new () in
  Session.add_user session "hi";
  let tui =
    Tui.create ~agent:"build" ~model:"model-a" ~provider:"prov-a"
      ~directory:"/tmp/proj" ~color_enabled:false session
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
  let state =
    Tui_app.create ~width:160 ~height:40 ~tabs tui
    |> fun state ->
    Tui_app.set_settings_stored state (fun setting ->
        if setting.Tui_dialogs.path = [ "tabs"; "layout" ] then
          Some (Tui_dialogs.SString "vertical")
        else None)
  in
  (* 3: vertical rail hit geometry + drag reorder *)
  check "vertical hit first"
    (match Tui_sidebar.tab_at_vertical ~width:42 tabs 1 with
     | Some (0, tab) -> tab.Tui_sidebar.session_id = "ses_1"
     | _ -> false);
  check "vertical hit separator none"
    (Tui_sidebar.tab_at_vertical ~width:42 tabs 3 = None);
  check "vertical hit third"
    (match Tui_sidebar.tab_at_vertical ~width:42 tabs 7 with
     | Some (2, tab) -> tab.Tui_sidebar.session_id = "ses_3"
     | _ -> false);
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Press `Left, (2, 1), []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Drag, (2, 7), []))
  in
  let state, action =
    Tui_app.step_term_event state (`Mouse (`Release, (2, 7), []))
  in
  check "vertical drag activates source"
    (action = Tui_app.Activate_session "ses_1");
  (* 2.6.3 pin: the activated tab sits first after the drop. *)
  check "vertical drag reorders"
    (List.map
       (fun (tab : Tui_sidebar.tab) -> tab.session_id)
       state.Tui_app.tabs.Tui_sidebar.tabs
     = [ "ses_1"; "ses_2"; "ses_3" ]);
  (* plain click on vertical rail activates (second tab, row 4;
     the active tab is pinned first) *)
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Press `Left, (2, 4), []))
  in
  let _state, action =
    Tui_app.step_term_event state (`Mouse (`Release, (2, 4), []))
  in
  check "vertical click activates"
    (action = Tui_app.Activate_session "ses_2");

  (* 5: Ctrl+Insert copies composer selection *)
  let input = Tui_input.create ~width:40 () in
  let input, _ = Tui_input.step input (Tui_input.Char "hello") in
  let input, _ = Tui_input.step input Tui_input.Select_all in
  let state = { state with Tui_app.input } in
  let _state, action =
    Tui_app.step_term_event state (`Key (`Insert, [ `Ctrl ]))
  in
  check "ctrl+insert copies selection"
    (action = Tui_app.Copy_selection "hello");

  (* 8: diff body anchors on a large diff (counter, not O(n^2)) *)
  let patch =
    List.init 2000 (fun i ->
        if i mod 100 = 0 then "@@ -1 +1 @@" else "+line")
    |> String.concat "\n"
  in
  let files =
    [
      {
        Tui_feature.file = "a.ml";
        patch;
        additions = 2000;
        deletions = 0;
        status = "modified";
      };
    ]
  in
  let lines, file_anchors, hunk_anchors =
    Tui_feature.diff_body_lines ~files ~visible:[ 0 ] ~reviewed:[]
  in
  check "diff lines" (List.length lines = 2002);
  check "diff file anchor" (file_anchors = [ (0, 0) ]);
  check "diff hunk anchors"
    (List.length hunk_anchors = 20
    && List.hd hunk_anchors = (0, 0, 1)
    && List.nth hunk_anchors 19 = (0, 19, 1901));

  (* 1: question form is the new form UI; no classic dock *)
  let view =
    Form_present.create_view ~title:"Pick"
      ~fields:
        [
          {
            Form_present.key = "one";
            title = Some "One";
            description = None;
            type_ = "string";
            required = true;
            custom = false;
            default = None;
            options = [ ("x", "X", None); ("y", "Y", None) ];
          };
        ]
  in
  check "question form single direct" (Form_present.single view);

  print_endline "test_v261a ok"
