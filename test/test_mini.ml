open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let type_text state text =
  List.fold_left
    (fun state c -> fst (Mini.step state (Mini.Char (String.make 1 c))))
    state
    (List.init (String.length text) (String.get text))

let () =
  (* Option validation mirrors packages/cli/src/mini.ts *)
  assert (Mini.validate_options Mini.default_options = Ok ());
  assert (
    Mini.validate_options
      { Mini.default_options with replay_limit = Some 0 }
    = Error "--replay-limit must be a positive integer");
  assert (
    Mini.validate_options { Mini.default_options with fork = true }
    = Error "--fork requires --continue or --session");
  assert (
    Mini.validate_options
      { Mini.default_options with model = Some "not-a-model" }
    = Error "--model must use the format provider/model[#variant]");
  (* mergeInput: piped stdin then --prompt *)
  assert (Mini.merge_input (Some "piped") (Some "prompt") = Some "piped\nprompt");
  assert (Mini.merge_input None (Some "prompt") = Some "prompt");
  assert (Mini.merge_input (Some "") None = None);
  (* Entry splash + first prompt placeholder + statusline *)
  let session = Session.create "ses_mini" in
  let options =
    {
      Mini.default_options with
      directory = "/home/user/project";
      version = "2.5.1";
      model = Some "openai/gpt-5#high";
    }
  in
  let state = Mini.create ~options session in
  assert state.Mini.first;
  let view = Mini.render ~width:80 ~height:24 state in
  assert (contains view "oc mini");
  assert (contains view "v2.5.1 · /home/user/project");
  assert (contains view "Ask anything, / for commands, @ for context…");
  assert (contains view "┃");
  assert (contains view "Build");
  assert (contains view "gpt-5 [high]");
  assert (contains view "OpenAI");
  assert (contains view "ctrl+p menu");
  assert (List.length (Mini.render_lines ~width:80 ~height:24 state) = 24);
  (* Submit enters scrollback with the user mark and session history *)
  let state = type_text state "hello mini" in
  let state, action = Mini.step state Mini.Enter in
  assert (action = Mini.Submit "hello mini");
  assert (Session.count session = 1);
  assert (not state.Mini.first);
  assert (Mini.placeholder_text state = "");
  let view = Mini.render ~width:80 ~height:24 state in
  assert (contains view "› hello mini");
  (* Empty submit is ignored with the original status text *)
  let state, action = Mini.step state Mini.Enter in
  assert (action = Mini.Status "empty prompt ignored");
  (* Prompt history: up from cursor 0, down restores the draft *)
  let state = type_text state "draft" in
  let state, _ = Mini.step state Mini.Home in
  let state, _ = Mini.step state Mini.Up in
  assert (state.Mini.input = "hello mini");
  let state, _ = Mini.step state Mini.End in
  let state, _ = Mini.step state Mini.Down in
  assert (state.Mini.input = "draft");
  (* Ctrl+c clears a live draft first, then two-press exit *)
  let state, action = Mini.step state Mini.Ctrl_c in
  assert (action = Mini.Continue && state.Mini.input = "");
  let state, action = Mini.step state Mini.Ctrl_c in
  assert (action = Mini.Continue && state.Mini.exit_armed);
  assert (contains (Mini.statusline ~width:80 state) "Press ctrl+c again to exit");
  let _, action = Mini.step state Mini.Ctrl_c in
  assert (action = Mini.Exit);
  (* Shell mode: ! at cursor 0, esc exits, submit returns to normal *)
  let state = Mini.create ~options (Session.create "ses_shell") in
  let state, _ = Mini.step state (Mini.Char "!") in
  assert (state.Mini.mode = Mini.Shell);
  assert (contains (Mini.placeholder_text state) "Run a command…");
  assert (contains (Mini.statusline ~width:80 state) "esc normal");
  let state = type_text state "git status" in
  let state, action = Mini.step state Mini.Enter in
  assert (action = Mini.Shell_submit "git status");
  assert (state.Mini.mode = Mini.Normal);
  (* Exit / new / compact commands *)
  let state = type_text state "/exit" in
  let _, action = Mini.step state Mini.Enter in
  assert (action = Mini.Exit);
  assert (Mini.is_exit_command ":q");
  assert (Mini.is_exit_command " /QUIT ");
  let state = Mini.create ~options (Session.create "ses_new") in
  let state = type_text state "hi" in
  let state, _ = Mini.step state Mini.Enter in
  let state = type_text state "/compact" in
  let state, action = Mini.step state Mini.Enter in
  assert (action = Mini.Compact);
  let state = type_text state "/new" in
  let state, action = Mini.step state Mini.Enter in
  assert (action = Mini.New_session);
  assert (state.Mini.first && state.Mini.entries = []);
  (* Interrupt is two-press while running *)
  let state = { state with Mini.phase = Mini.Running } in
  let state, action = Mini.step state Mini.Escape in
  assert (action = Mini.Continue && state.Mini.interrupt_armed);
  assert (
    contains (Mini.statusline ~width:80 state) "Press esc again to interrupt");
  let _, action = Mini.step state Mini.Escape in
  assert (action = Mini.Interrupt);
  (* Replay: newest replay-limit messages, --no-replay starts empty *)
  let session = Session.create "ses_replay" in
  Session.add_user session "one";
  Session.add_assistant session "two";
  Session.add_user session "three";
  let replayed =
    Mini.create
      ~options:{ options with replay = true; replay_limit = Some 2 }
      session
  in
  assert (List.length replayed.Mini.entries = 2);
  let view = Mini.render ~width:80 ~height:24 replayed in
  assert (contains view "two" && contains view "› three");
  assert (not (contains view "› one"));
  let not_replayed =
    Mini.create ~options:{ options with replay = false } session
  in
  assert (not_replayed.Mini.entries = []);
  (* Exit splash carries the continue command *)
  let exit_lines = Mini.exit_splash_lines ~width:80 replayed in
  assert (contains (String.concat "\n" exit_lines) "Continue");
  assert (
    contains (String.concat "\n" exit_lines) "opencode mini -s ses_replay");
  print_endline "test_mini ok"
