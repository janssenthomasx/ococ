open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let () =
  let session = Session.create "ses_test" in
  let state =
    Tui.create ~agent:"build" ~model:"gpt-5" ~provider:"OpenAI"
      ~directory:"~/project" session
  in
  (* Home render: logo, placeholder, metadata, footer hints *)
  let home = Tui.render ~color:false ~width:80 ~height:24 state in
  assert (contains home "█▀▀█");
  assert (contains home "Ask anything…");
  assert (contains home "Build · gpt-5 OpenAI");
  assert (contains home "shift+tab agents");
  assert (contains home "ctrl+p commands");
  assert (contains home "~/project");
  let lines = Tui.render_lines ~color:false ~width:80 ~height:24 state in
  assert (List.length lines = 24);
  (* Typing and submitting enters session history *)
  let state, action = Tui.step state (Tui.Char "h") in
  assert (action = Tui.Continue);
  let state, _ = Tui.step state (Tui.Char "i") in
  let state, action = Tui.step state Tui.Enter in
  assert (action = Tui.Submit "hi");
  assert (Session.count session = 1);
  let view = Tui.render ~color:false ~width:80 ~height:24 state in
  assert (contains view "┃ hi");
  (* Backspace and exit keys *)
  let state, _ = Tui.step state (Tui.Char "x") in
  let state, _ = Tui.step state Tui.Backspace in
  assert (state.Tui.input = "");
  let _, action = Tui.step state Tui.Ctrl_c in
  assert (action = Tui.Exit);
  let _, action = Tui.step state Tui.Ctrl_d in
  assert (action = Tui.Exit);
  (* Shell mode: ! on empty prompt, esc exits *)
  let state, _ = Tui.step state (Tui.Char "!") in
  assert (state.Tui.mode = Tui.Shell);
  assert (contains (Tui.placeholder_text state) "Run a command…");
  assert (Tui.metadata_line state = "Shell");
  let state, _ = Tui.step state Tui.Escape in
  assert (state.Tui.mode = Tui.Normal);
  (* Narrow terminal drops footer hints *)
  let narrow = Tui.render ~color:false ~width:40 ~height:20 state in
  assert (not (contains narrow "ctrl+p commands"));
  print_endline "test_tui ok"
