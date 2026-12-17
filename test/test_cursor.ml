open Ocaml_opencode_lib

(* 0.1.9 user screenshot: typing hello, the cursor sat on the row
   below the input text and the black bottom bar jumped while
   typing. Cursor geometry must match the rendered frame exactly
   (tab strip, session padding, home centering), and the prompt
   bottom border row must stay fixed per keystroke. *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let index_of haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then -1
    else if String.sub haystack i n = needle then i
    else go (i + 1)
  in
  go 0

let row_of lines needle =
  let rec go i = function
    | [] -> -1
    | line :: rest -> if contains line needle then i else go (i + 1) rest
  in
  go 0 lines

let make_state ?(history = false) ~width ~height () =
  let session = Session.create_new () in
  if history then Session.add_user session "earlier";
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let tabs =
    Tui_sidebar.create_tabs ~color_enabled:false
      [
        Tui_sidebar.make_tab ~title:"Stored" "ses_stored";
        Tui_sidebar.make_tab
          ~title:
            (if history then "Current"
             else Tui_sidebar.new_session_tab_title)
          ~draft:(not history) (Session.id session);
      ]
      (Session.id session)
  in
  Tui_app.create ~width ~height ~tabs tui

let check_typing ~history ~width ~height =
  let state = ref (make_state ~history ~width ~height ()) in
  let border_row = ref (-1) in
  let typed = ref "" in
  let check () =
    let lines =
      Tui_app.render_lines ~color:false ~width ~height !state
    in
    assert (List.length lines = height);
    let row = row_of lines "╹" in
    assert (row > 0);
    if !border_row < 0 then border_row := row
    else assert (row = !border_row);
    if !typed <> "" then begin
      let needle = "┃  " ^ !typed in
      let input_row = row_of lines needle in
      assert (input_row > 0);
      (* metadata and bottom border directly under the input *)
      assert (contains (List.nth lines (input_row + 2)) "Build");
      assert (input_row + 3 = row);
      match Tui_app.cursor_of_state !state with
      | Some (x, y) ->
          assert (y = input_row);
          let line = List.nth lines input_row in
          let byte_index = index_of line needle in
          assert (byte_index >= 0);
          let prefix = String.sub line 0 byte_index in
          assert (x = Tui.text_width prefix + Tui.text_width needle)
      | None -> assert false
    end
  in
  check ();
  String.iter
    (fun c ->
      let next, _ =
        Tui_app.step_term_event !state (`Key (`ASCII c, []))
      in
      state := next;
      typed := !typed ^ String.make 1 c;
      check ())
    "hello";
  (* autocomplete opening must not move cursor or bottom border *)
  let plain_state = !state in
  let options =
    List.init 5 (fun i ->
        Tui_input.completion_option ~kind:Tui_input.OFile
          ~display:(Printf.sprintf "src/file%d.ml" i)
          (Printf.sprintf "src/file%d.ml" i))
  in
  let state =
    {
      plain_state with
      Tui_app.input =
        {
          plain_state.Tui_app.input with
          autocomplete =
            Some
              {
                Tui_input.mode = Tui_input.Reference;
                index = 0;
                query = "fi";
                options;
                selected = 0;
              };
        };
    }
  in
  let lines = Tui_app.render_lines ~color:false ~width ~height state in
  assert (row_of lines "╹" = !border_row);
  assert (Tui_app.cursor_of_state state = Tui_app.cursor_of_state plain_state)

let () =
  (* home with a horizontal tab strip (stored + draft tabs) *)
  check_typing ~history:false ~width:160 ~height:40;
  check_typing ~history:false ~width:120 ~height:30;
  check_typing ~history:false ~width:80 ~height:24;
  (* session with a horizontal tab strip and column padding *)
  check_typing ~history:true ~width:160 ~height:40;
  check_typing ~history:true ~width:120 ~height:30;
  check_typing ~history:true ~width:80 ~height:24;

  (* --- Getting started card: Connect provider row and ✕ ---
     Press/release a cell apart (trackpad) still clicks. *)
  let click state (x, y) =
    let state, _ =
      Tui_app.step_term_event state (`Mouse (`Press `Left, (x, y), []))
    in
    Tui_app.step_term_event state
      (`Mouse (`Release, (x + 1, y), []))
  in
  let card_state () =
    let state = make_state ~history:true ~width:200 ~height:50 () in
    {
      state with
      Tui_app.sidebar =
        { state.Tui_app.sidebar with Tui_sidebar.onboarding = true };
    }
  in
  let state = card_state () in
  let lines = Tui_app.render_lines ~color:false ~width:200 ~height:50 state in
  let connect_row = row_of lines "Connect provider" in
  assert (connect_row > 0);
  let connect_x =
    Tui.text_width
      (String.sub (List.nth lines connect_row) 0
         (index_of (List.nth lines connect_row) "Connect provider"))
  in
  let state, _action = click state (connect_x + 2, connect_row) in
  assert (state.Tui_app.dialog <> None || state.Tui_app.connect_view <> None);
  let state = card_state () in
  let lines = Tui_app.render_lines ~color:false ~width:200 ~height:50 state in
  let title_row = row_of lines "Getting started" in
  assert (title_row > 0);
  let dismiss_x =
    Tui.text_width
      (String.sub (List.nth lines title_row) 0
         (index_of (List.nth lines title_row) "✕"))
  in
  let state, action = click state (dismiss_x - 1, title_row) in
  assert (action = Tui_app.Onboarding_dismiss);
  assert (not state.Tui_app.sidebar.Tui_sidebar.onboarding);

  (* --- OpenCode account device-code dialog: c/enter/esc keys
     and link/footer mouse hits --- *)
  let integration =
    Connect.integration ~id:"opencode" ~name:"OpenCode"
      ~methods:
        [
          Auth_login.OAuth_method
            { id = "console"; label = "OpenCode account"; form = None };
        ]
      ~connections:[] ()
  in
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state =
    Tui_app.create ~width:120 ~height:40 ~integrations:[ integration ] tui
  in
  let state, _ = Tui_app.dispatch_command state "provider.connect" in
  let enter = `Key (`ASCII 'M', [ `Ctrl ]) in
  let state, _action = Tui_app.step_term_event state enter in
  let attempt : Connect.attempt =
    {
      attempt_id = "att-1";
      url = "https://opencode.ai/device?code=ABCD";
      instructions = "Enter code: ABCD-EFGH";
      notice = None;
      mode = `Auto;
      paste = false;
      expires_ms = 0;
    }
  in
  let state = Tui_app.set_connect_attempt state attempt in
  assert (state.Tui_app.connect_view <> None);
  let _state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'c', []))
  in
  assert (action = Tui_app.Connect_oauth_copy "ABCD-EFGH");
  let _state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Connect_oauth_open attempt.url);
  let state, _action =
    Tui_app.step_term_event state (`Key (`Escape, []))
  in
  assert (state.Tui_app.connect_view = None);
  (* mouse: click the rendered link row and footer buttons *)
  let state = Tui_app.set_connect_attempt
      (let state, _ = Tui_app.dispatch_command
           (Tui_app.create ~width:120 ~height:40
              ~integrations:[ integration ] tui)
           "provider.connect" in
       let state, _ = Tui_app.step_term_event state enter in
       state)
      attempt in
  let screen =
    Tui_notty.render_to_string ~width:120 ~height:40
      (Tui_app.image_of_state state)
  in
  let screen_lines = String.split_on_char '\n' screen in
  let link_row = row_of screen_lines "opencode.ai/device" in
  assert (link_row > 0);
  let link_x = index_of (List.nth screen_lines link_row) "opencode.ai" in
  let _state, action = click state (link_x + 2, link_row) in
  assert (action = Tui_app.Connect_oauth_open attempt.url);
  let footer_row = row_of screen_lines "copy code" in
  assert (footer_row > 0);
  let copy_x = index_of (List.nth screen_lines footer_row) "copy code" in
  let _state, action = click state (copy_x + 2, footer_row) in
  assert (action = Tui_app.Connect_oauth_copy "ABCD-EFGH");
  let open_x = index_of (List.nth screen_lines footer_row) "open link" in
  assert (open_x > copy_x);
  let _state, action = click state (open_x + 2, footer_row) in
  assert (action = Tui_app.Connect_oauth_open attempt.url);
  print_endline "test_cursor ok"
