open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let fg_seq (c : Tui_theme.color) =
  Printf.sprintf "38;2;%d;%d;%d" c.r c.g c.b

let bg_seq (c : Tui_theme.color) =
  Printf.sprintf "48;2;%d;%d;%d" c.r c.g c.b

(* Render ANSI lines through the notty adapter and back to ANSI:
   fg+bg and bold+fg must both survive (regression: each SGR
   sequence used to replace the attribute, dropping fg whenever
   bg followed, so themed text rendered default white). *)
let roundtrip lines =
  Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width:80
    ~height:(max 1 (List.length lines))
    (Tui_notty.image_of_lines lines)

let () =
  let theme = Tui_theme.default in
  let blue = Tui_theme.hue_get theme.hue.blue 400 in
  let raised = theme.background_raised_base in
  (* fg + bg in one style *)
  let ansi =
    roundtrip
      [ Tui_theme.style ~fg:blue ~bg:raised "Build" ]
  in
  assert (contains ansi (fg_seq blue));
  assert (contains ansi (bg_seq raised));
  assert (contains ansi "Build");
  (* bold + fg + bg *)
  let ansi =
    roundtrip
      [
        Tui_theme.style ~fg:theme.text_feedback_warning.base ~bg:raised
          ~bold:true "high";
      ]
  in
  assert (contains ansi (fg_seq theme.text_feedback_warning.base));
  assert (contains ansi (bg_seq raised));
  (* nested style: outer bg continues after inner fg segment *)
  let line =
    Tui_theme.style ~bg:raised
      ("  "
      ^ Tui_theme.style ~fg:blue "Build"
      ^ "  ")
  in
  let ansi = roundtrip [ line ] in
  assert (contains ansi (fg_seq blue));
  assert (contains ansi (bg_seq raised));
  (* metadata: agent is categorical blue, model base, provider
     muted, variant warning bold; prompt border is agent color *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~agent:"build" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" ~model_label:"Muse Ember 1.1 Free"
      ~provider_label:"OpenCode" ~variant:"high" ~directory:"/tmp"
      session
  in
  let ansi = roundtrip (Tui.prompt_lines ~width:80 tui) in
  assert (contains ansi (fg_seq blue));
  assert (contains ansi (fg_seq theme.text_feedback_warning.base));
  assert (contains ansi (fg_seq theme.text_muted));
  assert (contains ansi (bg_seq (Tui_theme.decrease theme raised 1)));
  (* markdown: heading/code/link/emphasis colors + syntax tokens
     in fenced code *)
  let lines =
    Tui_message.markdown_lines ~width:80
      "# Title\n\nSome `code` and [link](https://example.com) and *em*\n\n```ocaml\nlet x = f \"s\" 42 (* c *)\n```"
  in
  let ansi = roundtrip lines in
  assert (contains ansi (fg_seq theme.markdown.heading));
  assert (contains ansi (fg_seq theme.markdown.code));
  assert (contains ansi (fg_seq theme.markdown.link_text));
  assert (contains ansi (fg_seq theme.markdown.emphasis));
  assert (contains ansi (fg_seq theme.syntax.keyword));
  assert (contains ansi (fg_seq theme.syntax.string_));
  assert (contains ansi (fg_seq theme.syntax.number));
  assert (contains ansi (fg_seq theme.syntax.function_));
  (* diff added/removed fg+bg survive *)
  let lines =
    Tui_message.diff_lines ~width:80
      "@@ -1 +1 @@\n-old\n+new\n ctx"
  in
  let ansi = roundtrip lines in
  assert (contains ansi (fg_seq theme.diff.text_added));
  assert (contains ansi (fg_seq theme.diff.text_removed));
  assert (contains ansi (bg_seq theme.diff.background_added));
  assert (contains ansi (bg_seq theme.diff.background_removed));
  print_endline "test_tui_color ok"
