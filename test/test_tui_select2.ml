(* Select dialog pixel layer + structured usage + rename prompt +
   mouse event layer (ui/dialog-select.tsx, ui/dialog-prompt.tsx,
   component/usage.tsx, ui/dialog.tsx backdrop/footer, ui/toast.tsx). *)

open Ocaml_opencode_lib

let theme = Tui_theme.default

let render ~width ~height img = Tui_notty.render_to_string ~width ~height img
let lines_of ~width ~height img =
  render ~width ~height img |> String.split_on_char '\n'

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let col_of line needle =
  let rec go i =
    if i + String.length needle > String.length line then -1
    else if String.sub line i (String.length needle) = needle then
      Tui.text_width (String.sub line 0 i)
    else go (i + 1)
  in
  go 0

let row_of lines needle =
  let rec go i = function
    | [] -> -1
    | line :: rest -> if contains line needle then i else go (i + 1) rest
  in
  go 0 lines

let fg_seq (c : Tui_theme.color) = Printf.sprintf "38;2;%d;%d;%d" c.r c.g c.b
let bg_seq (c : Tui_theme.color) = Printf.sprintf "48;2;%d;%d;%d" c.r c.g c.b

let models : Tui_dialog.model_entry list =
  [
    {
      provider_id = "opencode";
      provider_name = "OpenCode";
      model_id = "muse-ember-1.1-free";
      name = "Ember Free";
      favorite = true;
      free = true; detail_text = None; recent_rank = None; favorite_rank = None;
    };
    {
      provider_id = "anthropic";
      provider_name = "Anthropic";
      model_id = "claude-x";
      name = "Claude X";
      favorite = false;
      free = false; detail_text = None; recent_rank = None; favorite_rank = None;
    };
  ]

let () =
  (* --- select pixel: search-in-title header at list inset,
         category, bar gutter, current marker, footer band --- *)
  let dialog =
    {
      (Tui_dialog.model_dialog ~theme ~current:"anthropic/claude-x" models)
      with
      selected = 0;
    }
  in
  assert dialog.search_in_title;
  let lay = Tui_dialog.layout ~width:80 ~height:40 dialog in
  assert (lay.box_width = 60 && lay.box_x = 10 && lay.box_y = 10);
  assert (lay.header_y = 11 && lay.list_y = 13);
  let img = Tui_pixel.select_image ~theme ~width:80 ~height:40 dialog in
  let lines = lines_of ~width:80 ~height:40 img in
  assert (col_of (List.nth lines 11) "Search models" = 14);
  assert (col_of (List.nth lines 11) "esc" = 63);
  (* favorite model heads the Favorites section and leaves the listed
     Free group (dialog-model.tsx toOptions/listed) *)
  assert (row_of lines "Favorites" = 13);
  assert (col_of (List.nth lines 13) "Favorites" = 14);
  (* first row active: bar at box edge, title at list inset *)
  assert (row_of lines "Ember Free" = 14);
  assert (col_of (List.nth lines 14) "┃" = 10);
  assert (col_of (List.nth lines 14) "Ember Free" = 14);
  assert (col_of (List.nth lines 14) "*" = 65);
  (* category gap row then Anthropic, current marker ▪ *)
  assert (row_of lines "Anthropic" = 16);
  assert (row_of lines "Claude X" = 17);
  assert (col_of (List.nth lines 17) "▪" = 12);
  (* footer band actions right-aligned, labels at list column side *)
  let footer_row = row_of lines "connect integration" in
  assert (footer_row = lay.list_y + lay.list_height + 2);
  assert (contains (List.nth lines footer_row) "ctrl+a");
  assert (contains (List.nth lines footer_row) "favorite");
  (* active row background + footer band background colors *)
  let raw = Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width:80 ~height:40 img in
  assert (contains raw (bg_seq theme.background_action_primary.focused));
  assert (contains raw (bg_seq theme.dialog_background_raised_high));
  (* footer hover highlight *)
  let img =
    Tui_pixel.select_image ~theme ~width:80 ~height:40 ~footer_hovered:0
      dialog
  in
  assert (contains (Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width:80 ~height:40 img)
            (bg_seq theme.dialog_action_hovered));

  (* scroll window: limit floor(40/2)-6 = 14 rows, selected kept *)
  let many =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Many"
      ~title_placeholder:"Search" ~search_in_title:true
      (List.init 30 (fun i ->
           Tui_dialog.make_item
             ~value:(string_of_int i)
             ~title:(Printf.sprintf "item-%02d" i) ()))
  in
  let many = { many with selected = 29 } in
  let lay = Tui_dialog.layout ~width:80 ~height:40 many in
  assert (lay.list_height = 14);
  assert (lay.scroll_offset = 16);
  let lines =
    lines_of ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 many)
  in
  assert (row_of lines "item-29" = lay.list_y + 13);
  assert (row_of lines "item-00" = -1);

  (* empty / no-results wording *)
  let empty =
    Tui_dialog.create ~kind:Tui_dialog.Commands ~title:"Empty"
      ~title_placeholder:"Search" []
  in
  let lines =
    lines_of ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 empty)
  in
  assert (row_of lines "No items available" >= 0);
  let empty = { empty with filter = "zzz" } in
  let lines =
    lines_of ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 empty)
  in
  assert (row_of lines "No results found" >= 0);

  (* --- mouse: hover/down move, up selects, backdrop/esc close,
         footer click --- *)
  let dialog =
    Tui_dialog.model_dialog ~theme ~current:"anthropic/claude-x" models
  in
  let lay = Tui_dialog.layout ~width:80 ~height:40 dialog in
  let claude_y = lay.list_y + 4 in
  let dialog', action =
    Tui_dialog.mouse_step ~width:80 ~height:40 dialog
      Tui_dialog.Mouse_move ~x:20 ~y:claude_y
  in
  assert (action = Tui_dialog.Mouse_continue && dialog'.selected = 1);
  let _, action =
    Tui_dialog.mouse_step ~width:80 ~height:40 dialog' Tui_dialog.Mouse_up
      ~x:20 ~y:claude_y
  in
  assert (action = Tui_dialog.Mouse_select "anthropic/claude-x");
  let _, action =
    Tui_dialog.mouse_step ~width:80 ~height:40 dialog Tui_dialog.Mouse_up
      ~x:0 ~y:0
  in
  assert (action = Tui_dialog.Mouse_close);
  let _, action =
    Tui_dialog.mouse_step ~width:80 ~height:40 dialog Tui_dialog.Mouse_up
      ~x:64 ~y:lay.header_y
  in
  assert (action = Tui_dialog.Mouse_close);
  (match lay.footer_y with
   | Some fy ->
       let _, action =
         Tui_dialog.mouse_step ~width:80 ~height:40 dialog
           Tui_dialog.Mouse_up ~x:64 ~y:fy
       in
       assert (action = Tui_dialog.Mouse_footer 1)
   | None -> assert false);

  (* --- structured usage rows --- *)
  let rows =
    [
      Tui_dialogs.usage_row ~value:"go:rolling" ~title:"5-hour"
        ~category:"OpenCode Go" ~description:"resets soon"
        ~footer:"42% used" ();
      Tui_dialogs.usage_row ~value:"go:weekly" ~title:"Weekly"
        ~category:"OpenCode Go" ~description:"resets later"
        ~footer:"100% used" ~footer_danger:true ();
      Tui_dialogs.usage_row ~value:"opencode/model-a" ~title:"Model A"
        ~category:"Console limits" ~footer:"$3.00 left"
        ~footer_selected_only:true ();
      Tui_dialogs.usage_row ~value:"opencode/model-b" ~title:"Model B"
        ~category:"Console limits" ~footer:"$0.00 left"
        ~footer_danger:true ~footer_selected_only:true ();
    ]
  in
  let view =
    Tui_dialogs.Usage_limits_view
      { description = "Workspace: acme · Resets tomorrow"; rows }
  in
  let img = Tui_pixel.usage_view_image ~theme ~width:80 ~height:40 view in
  let lines = lines_of ~width:80 ~height:40 img in
  assert (row_of lines "Usage" >= 0);
  assert (row_of lines "Workspace: acme" >= 0);
  assert (row_of lines "Search models" > row_of lines "Workspace: acme");
  assert (row_of lines "OpenCode Go" > row_of lines "Search models");
  assert (row_of lines "5-hour" >= 0);
  assert (contains (List.nth lines (row_of lines "5-hour")) "42% used");
  assert (contains (List.nth lines (row_of lines "5-hour")) "resets soon");
  (* model footer hidden until selected *)
  assert (row_of lines "$3.00 left" = -1);
  let dialog =
    Tui_dialogs.usage_dialog ~theme
      ~description:"Workspace: acme" rows
  in
  let dialog = { dialog with selected = 2 } in
  let lines =
    lines_of ~width:80 ~height:40
      (Tui_pixel.select_image ~theme ~width:80 ~height:40 dialog)
  in
  assert (contains (List.nth lines (row_of lines "Model A")) "$3.00 left");
  assert (row_of lines "$0.00 left" = -1);
  (* danger footer color on the limited Go row *)
  let raw =
    Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width:80 ~height:40
      (Tui_pixel.usage_view_image ~theme ~width:80 ~height:40 view)
  in
  assert (contains raw (fg_seq theme.text_feedback_error.base));
  (* empty limits view *)
  let img =
    Tui_pixel.usage_view_image ~theme ~width:80 ~height:40
      (Tui_dialogs.Usage_limits_view { description = ""; rows = [] })
  in
  assert (contains (render ~width:80 ~height:40 img) "No limits apply");

  (* usage model detail *)
  let detail : Tui_dialogs.usage_model_detail =
    {
      model_name = "Model A";
      left = Some "$3.00";
      resets = Some "tomorrow";
      short = false;
      reached = false;
      limits =
        [
          ("$7.00", "$10.00", "per workspace");
          ("$1.00", "$5.00", "per model");
        ];
    }
  in
  let img = Tui_pixel.usage_model_image ~theme ~width:80 ~height:40 detail in
  let lines = lines_of ~width:80 ~height:40 img in
  assert (contains (List.nth lines (row_of lines "Model A")) "Usage ›");
  assert (row_of lines "$3.00 remaining" >= 0);
  assert (row_of lines "Resets tomorrow" >= 0);
  assert (contains (List.nth lines (row_of lines "$7.00 used")) "•");
  assert (contains (List.nth lines (row_of lines "$1.00 used")) "-");
  assert (row_of lines "per workspace" >= 0);

  (* --- rename prompt --- *)
  let img =
    Tui_pixel.prompt_image ~theme ~width:80 ~height:40
      ~title:Tui_dialogs.rename_title
      ~placeholder:Tui_dialogs.rename_placeholder ~value:"" ~cursor:0 ()
  in
  let lines = lines_of ~width:80 ~height:40 img in
  assert (row_of lines "Rename session" = 11);
  assert (col_of (List.nth lines 11) "Rename session" = 13);
  assert (row_of lines "Session title" = 13);
  assert (col_of (List.nth lines 13) "Session title" = 13);
  let lay = Tui_pixel.prompt_layout ~width:80 ~height:40 () in
  assert (row_of lines "Submit" = lay.prompt_button_y);
  assert (col_of (List.nth lines lay.prompt_button_y) "Submit"
          = lay.prompt_button_x + 1);
  let img =
    Tui_pixel.prompt_image ~theme ~width:80 ~height:40
      ~title:Tui_dialogs.rename_title
      ~placeholder:Tui_dialogs.rename_placeholder ~value:"My session"
      ~cursor:2 ()
  in
  let lines = lines_of ~width:80 ~height:40 img in
  assert (col_of (List.nth lines 13) "My session" = 13);
  assert (Tui_pixel.prompt_cursor ~width:80 ~height:40
            ~value:"My session" ~cursor:2 = (15, 13));

  (* --- app mouse layer: select hover/click, backdrop, rename
         submit button, toast hover/activate --- *)
  let dir = Filename.get_temp_dir_name () in
  let session = Session.create "ses_select2" in
  let tui = Tui.create ~directory:dir session in
  let state =
    Tui_app.create ~width:80 ~height:40 ~models
      ~usage_view:view tui
  in
  let state, _ = Tui_app.dispatch_command state "model.list" in
  assert (Tui_app.dialog_open state);
  let lay =
    match state.dialog with
    | Some (_, dialog) -> Tui_dialog.layout ~width:80 ~height:40 dialog
    | None -> assert false
  in
  let claude_y = lay.list_y + 4 in
  let state, action =
    Tui_app.step_term_event state (`Mouse (`Drag, (20, claude_y), []))
  in
  assert (action = Tui_app.Continue);
  (match state.dialog with
   | Some (_, dialog) -> assert (dialog.selected = 1)
   | None -> assert false);
  let state, action =
    Tui_app.step_term_event state (`Mouse (`Release, (20, claude_y), []))
  in
  assert (action = Tui_app.Model_selected "anthropic/claude-x");
  assert (not (Tui_app.dialog_open state));
  (* backdrop click closes *)
  let state, _ = Tui_app.dispatch_command state "model.list" in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Release, (0, 0), []))
  in
  assert (not (Tui_app.dialog_open state));
  (* usage structured opens select; go row stays, model row detail *)
  let state, _ = Tui_app.dispatch_command state "usage.show" in
  (match state.dialog with
   | Some (Tui_app.Usage_select, _) -> ()
   | _ -> assert false);
  let lay =
    match state.dialog with
    | Some (_, dialog) -> Tui_dialog.layout ~width:80 ~height:40 dialog
    | None -> assert false
  in
  let go_y = lay.list_y + 1 in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Release, (20, go_y), []))
  in
  (match state.dialog with
   | Some (Tui_app.Usage_select, _) -> ()
   | _ -> assert false);
  let model_y = lay.list_y + 5 in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Release, (20, model_y), []))
  in
  (match state.panel with
   | Some (Tui_app.Usage_model, _) -> ()
   | _ -> assert false);
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Release, (0, 0), []))
  in
  assert (not (Tui_app.dialog_open state));
  (* rename: type, cursor left, insert, click Submit *)
  let state, _ = Tui_app.dispatch_command state "session.rename" in
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'A', []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'B', []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Left, []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'X', []))
  in
  assert (state.rename_text = "AXB");
  assert (Tui_app.cursor_of_state state <> None);
  let lay = Tui_pixel.prompt_layout ~width:80 ~height:40 () in
  let state, action =
    Tui_app.step_term_event state
      (`Mouse (`Release, (lay.prompt_button_x + 2, lay.prompt_button_y), []))
  in
  (match action with
   | Tui_app.Rename_submit (_, "AXB") -> ()
   | _ -> assert false);
  (* toast hover + click *)
  let state =
    Tui_app.show_toast state
      (Tui_screens.toast_make ~variant:Tui_screens.Toast_info
         ~action_label:"Switch model" "Limit reached")
  in
  let tx, ty, _tw, _th =
    match
      Tui_pixel.toast_box ~theme ~width:80 state.toast_queue
    with
    | Some box -> box
    | None -> assert false
  in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Drag, (tx + 2, ty + 1), []))
  in
  assert state.toast_hovered;
  let _state, action =
    Tui_app.step_term_event state
      (`Mouse (`Release, (tx + 2, ty + 1), []))
  in
  assert (action = Tui_app.Toast_action "Switch model");

  print_endline "test_tui_select2 ok"
