(* qdlg: question form pending across tab/dialog switch +
   input cursor position/shape. Original: forms are pending
   per session (data.session.form.list), switching away hides
   that session's form and returning re-shows it; the custom /
   textual textarea carries the configured cursor
   (default block, blinking). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_qdlg: " ^ name)

let contains needle lines =
  List.exists
    (fun line ->
      let n = String.length needle and m = String.length line in
      let rec go i =
        i + n <= m && (String.sub line i n = needle || go (i + 1))
      in
      go 0)
    lines

let field ?(custom = false) ?(type_ = "string") key options :
    Form_present.field =
  {
    key;
    title = Some key;
    description = Some ("Question " ^ key);
    type_;
    required = true;
    custom;
    default = None;
    options;
  }

let session_with text =
  let session = Session.create_new () in
  Session.add_user session text;
  session

let state_of session =
  let tui = Tui.create ~color_enabled:false session in
  Tui_app.create ~width:80 ~height:24 tui

let lines state =
  Tui_app.render_lines ~color:false ~width:80 ~height:24 state

let row_of needle state =
  let rec go i = function
    | [] -> failwith ("row not found: " ^ needle)
    | line :: rest -> if contains needle [ line ] then i else go (i + 1) rest
  in
  go 0 (lines state)

let () =
  (* --- pending form: switch away hides, switch back re-shows --- *)
  let a = session_with "first" in
  let b = session_with "second" in
  let view =
    Form_present.create_view ~title:"Pick"
      ~fields:
        [
          field ~custom:true "color"
            [ ("red", "Red", None); ("blue", "Blue", None) ];
        ]
  in
  let state = Tui_app.set_form_prompt (state_of a) (Some view) in
  check "form shown in owner session"
    (contains "Type your own answer" (lines state));
  let state = Tui_app.switch_session state b in
  check "form hidden in other session"
    (not (contains "Type your own answer" (lines state)));
  check "form still pending after switch away"
    (Tui_app.form_prompt_of state <> None);
  let state = Tui_app.switch_session state a in
  check "form re-shown on return"
    (contains "Type your own answer" (lines state));

  (* --- cursor: options not editing -> no input cursor;
     custom editing -> cursor on the custom row at text end --- *)
  check "no cursor while picking options"
    (Tui_app.cursor_of_state state = None);
  let view, _ = Form_present.step_view view Form_present.Down_key in
  let view, _ = Form_present.step_view view Form_present.Down_key in
  let view, _ = Form_present.step_view view Form_present.Enter_key in
  check "editing after enter on custom" view.editing;
  let view, _ =
    Form_present.step_view view (Form_present.Char_key "hi")
  in
  let state = Tui_app.set_form_prompt state (Some view) in
  let custom_row = row_of "3. hi" state in
  (match Tui_app.cursor_of_state state with
   | Some (x, y) ->
       check "custom cursor row" (y = custom_row);
       (* border+pad+prefix "  3. " then text "hi": cursor after *)
       check "custom cursor col" (x >= 10 && x <= 14)
   | None -> check "custom cursor present" false);

  (* --- textual field cursor on its input row --- *)
  let view =
    Form_present.create_view ~title:"Name"
      ~fields:[ field "name" [] ]
  in
  let view, _ =
    Form_present.step_view view (Form_present.Char_key "abc")
  in
  let state = Tui_app.set_form_prompt (state_of a) (Some view) in
  let input_row = row_of "abc" state in
  (match Tui_app.cursor_of_state state with
   | Some (_x, y) -> check "textual cursor row" (y = input_row)
   | None -> check "textual cursor present" false);

  (* --- cursor shape: DECSCUSR emitted, style change repaints --- *)
  let diff = Tui_notty.create_frame_diff () in
  let image = Notty.I.string Notty.A.empty "hello" in
  let out =
    Tui_notty.diff_frame_output ?cursor_style:(Some 1) diff ~width:80
      ~height:24 image ~cursor:(Some (3, 2))
  in
  check "block blinking DECSCUSR" (contains "\027[1 q" [ out ]);
  let out =
    Tui_notty.diff_frame_output ?cursor_style:(Some 5) diff ~width:80
      ~height:24 image ~cursor:(Some (3, 2))
  in
  check "line blinking DECSCUSR on style change"
    (contains "\027[5 q" [ out ]);

  (* --- esc: dismiss cancels, editing esc only closes edit --- *)
  let view =
    Form_present.create_view ~title:"Pick"
      ~fields:
        [
          field ~custom:true "color"
            [ ("red", "Red", None); ("blue", "Blue", None) ];
        ]
  in
  let _view, outcome = Form_present.step_view view Form_present.Escape_key in
  check "esc dismisses form" (outcome = Some Form_present.Cancelled);
  let view = { view with editing = true } in
  let view, outcome = Form_present.step_view view Form_present.Escape_key in
  check "esc closes custom edit only"
    (outcome = None && not view.editing);
  let settled =
    Tool_loop.settle
      (Tool_loop.call ~id:"call_q" ~name:"question" (Message.Object []))
      Tool_loop.Declined
  in
  check "dismissed settlement aborted message"
    (match settled.content with
     | Message.Tool { state = Message.Error { error; _ }; _ } ->
         error.type_ = "aborted"
         && error.message = "The user dismissed this question"
     | _ -> false);

  print_endline "test_qdlg ok"
