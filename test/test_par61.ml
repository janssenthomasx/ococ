(* par61 TUI deep sweep: leader+q layer enablement (queued vs
   app.exit), form tab commits text, permission Always replies
   immediately + ctrl+d dismiss, scrollbar/mouse config
   defaults, shell message rendering. *)
open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_par61: " ^ name)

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
    required = false;
    custom;
    default = None;
    options;
  }

let () =
  (* leader_commands: q maps to both app.exit and queued_prompts *)
  let bindings = Tui_keybind.resolve (Json.Object []) in
  let commands = Tui_keybind.leader_commands bindings "q" in
  check "leader q has app.exit" (List.mem "app.exit" commands);
  check "leader q has queued"
    (List.mem "session.queued_prompts" commands);

  (* keybind overrides: comma list, KeyStroke object, aliases,
     leader none *)
  let bindings =
    Tui_keybind.resolve
      (Json.Object
         [
           ( "keybinds",
             Json.Object
               [
                 ("command.palette.show", Json.String "ctrl+p,ctrl+o");
                 ( "session.page.up",
                   Json.Object
                     [
                       ("name", Json.String "pgup");
                       ("ctrl", Json.Bool true);
                     ] );
                 ("app.exit", Json.String "ctrl+enter");
                 ("leader", Json.String "none");
               ] );
         ])
  in
  check "comma bindings"
    (Tui_keybind.matches bindings "command.palette.show" "ctrl+o");
  check "keystroke object + pgup alias"
    (Tui_keybind.matches bindings "session.page.up" "ctrl+pageup");
  check "enter alias"
    (Tui_keybind.matches bindings "app.exit" "ctrl+return");
  check "leader none" (Tui_keybind.leader_key bindings = "");
  check "leader none not leader key"
    (not (Tui_keybind.is_leader_key bindings "ctrl+x"));

  (* defaults: scrollbar off, mouse on *)
  check "scrollbar default off"
    (not Tui_screens.default_data.session_scrollbar);
  check "mouse default on" Tui_screens.default_data.mouse_enabled;

  (* form: tab commits textual input before switching *)
  let view =
    Form_present.create_view ~title:"Pick"
      ~fields:
        [
          field "name" [];
          field "color" [ ("red", "Red", None); ("blue", "Blue", None) ];
        ]
  in
  let view, _ = Form_present.step_view view (Form_present.Char_key "a") in
  let view, _ = Form_present.step_view view (Form_present.Char_key "b") in
  let view, outcome = Form_present.step_view view Form_present.Tab_key in
  check "tab no outcome" (outcome = None);
  check "tab moved" (view.tab = 1);
  check "tab committed text"
    (List.assoc_opt "name" view.answers = Some (Json.String "ab"));
  (* shift-tab back keeps the committed answer in the textarea *)
  let view, _ =
    Form_present.step_view view Form_present.Shift_tab_key
  in
  check "shift-tab back" (view.tab = 0);
  check "answer kept"
    (List.assoc_opt "name" view.answers = Some (Json.String "ab"));

  (* shell message renders command + output in transcript *)
  let session = Session.create_new () in
  ignore
    (Session.add_message session
       (Message.shell ~shellID:"sh_1" ~command:"echo hello-shell"
          ~status:"exited" ~exit:0.
          ~output:
            {
              Message.output = "hello-shell\n";
              cursor = 12;
              size = 12;
              truncated = false;
            }
          ()));
  let tui = Tui.create ~color_enabled:false session in
  let state = Tui_app.create ~width:100 ~height:24 tui in
  let lines = Tui_app.render_lines ~color:false ~width:100 ~height:24 state in
  check "shell command shown" (contains "$ echo hello-shell" lines);
  check "shell output shown" (contains "hello-shell" lines);
  check "shell in llm context"
    (match Session.history session with
     | [ message ] ->
         (match Message.llm_user_text message with
          | Some text -> contains "echo hello-shell" [ text ]
          | None -> false)
     | _ -> false);

  (* leader+q with draft text is swallowed, empty prompt exits *)
  let session = Session.create_new () in
  Session.add_user session "hi";
  let tui = Tui.create ~color_enabled:false session in
  let state = Tui_app.create ~width:100 ~height:24 tui in
  let type_text state text =
    String.fold_left
      (fun state c ->
        fst
          (Tui_app.step_term_event state
             (`Key (`ASCII c, []))))
      state text
  in
  let leader_q state =
    let state, _ =
      Tui_app.step_term_event state (`Key (`ASCII 'x', [ `Ctrl ]))
    in
    Tui_app.step_term_event state (`Key (`ASCII 'q', []))
  in
  let state = type_text state "draft" in
  let state, action = leader_q state in
  check "leader+q draft swallowed" (action = Tui_app.Continue);
  check "draft kept" (state.input.text = "draft");
  let state, _ =
    Tui_app.step_term_event state (`Key (`ASCII 'u', [ `Ctrl ]))
  in
  let _, action = leader_q state in
  check "leader+q empty exits" (action = Tui_app.Exit);
  (* transcript: footer only on terminal steps *)
  let model : Message.model_ref =
    { id = "m1"; providerID = "p1"; variant = None }
  in
  let lines_of message =
    Tui_message.message_lines ~color:false ~width:100 message
  in
  let intermediate =
    Message.assistant_text ~agent:"build" ~model ~finish:"tool-calls"
      "working"
  in
  check "no footer on tool-calls step"
    (not (contains "Build" (lines_of intermediate)));
  let terminal =
    Message.assistant_text ~agent:"build" ~model ~finish:"stop" "done"
  in
  check "footer on terminal step" (contains "Build" (lines_of terminal));

  (* compaction divider + summary + usage *)
  let compaction : Message.t =
    Message.Compaction
      {
        base = Message.base ();
        reason = "manual";
        status =
          Message.Compaction_completed
            {
              model = None;
              credentialID = None;
              native_messages = None;
              native_extra = [];
              summary = "Summary text here";
              cost = None;
              tokens =
                Some
                  {
                    Message.input = 100.;
                    output = 20.;
                    reasoning = 5.;
                    cache_read = 10.;
                    cache_write = 0.;
                  };
            };
      }
  in
  let lines = lines_of compaction in
  check "compaction label" (contains "Compaction" lines);
  check "compaction usage" (contains "110 in" lines);
  check "compaction summary" (contains "Summary text here" lines);

  (* diff: first hunk header not rendered, second is *)
  let patch =
    "--- a/f\n+++ b/f\n@@ -1 +1 @@\n-old\n+new\n@@ -5 +5 @@\n-a\n+b\n"
  in
  let lines =
    Tui_message.diff_lines ~color:false ~width:80 patch
  in
  check "first hunk header hidden"
    (not (contains "@@ -1 +1 @@" lines));
  check "second hunk header shown" (contains "@@ -5 +5 @@" lines);

  (* palette: session commands present, scroll commands absent *)
  let palette = Tui_dialog.command_palette () in
  let values =
    List.map (fun (item : Tui_dialog.item) -> item.value) palette.options
  in
  check "palette rename" (List.mem "session.rename" values);
  check "palette help" (List.mem "help.show" values);
  check "palette no page up"
    (not (List.mem "session.page.up" values));
  print_endline "test_par61 ok"
