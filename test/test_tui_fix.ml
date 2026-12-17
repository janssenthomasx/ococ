(* Regression: real-terminal Enter must submit. notty reports CR
   as ASCII 'M'+ctrl and LF (ctrl+j) as `Enter; create_term clears
   ICRNL so the tty does not translate CR to LF before notty sees
   it (that made Enter insert a newline: prompt text on the line
   above an empty cursor line, /models never dispatching).
   Missing system dependencies are checked before startup
   (Cli dependency gate) instead of hanging inside the TUI. *)

open Ocaml_opencode_lib

let () =
  (* CR = return/submit, LF = newline, in every key layer *)
  let cr : Notty.Unescape.event = `Key (`ASCII 'M', [ `Ctrl ]) in
  let lf : Notty.Unescape.event = `Key (`Enter, []) in
  assert (Tui_notty.is_return cr);
  assert (not (Tui_notty.is_newline cr));
  assert (Tui_notty.is_newline lf);
  assert (not (Tui_notty.is_return lf));
  assert (Tui_notty.tui_key_of_event cr = Some Tui.Enter);
  assert (Tui_notty.dialog_key_of_event cr = Tui_dialog.Enter);
  (* autocomplete: Enter on /mo selects /models and dispatches *)
  let candidates =
    {
      Tui_input.no_candidates with
      commands =
        [
          Tui_input.completion_option ~kind:Tui_input.OCommand
            ~display:"/models" ~description:"Switch model" "models";
        ];
    }
  in
  let input =
    Tui_input.create ~width:80 ()
    |> fun s -> { s with Tui_input.text = "/mo"; cursor = 3 }
  in
  let input = Tui_input.refresh_autocomplete input candidates in
  assert (input.Tui_input.autocomplete <> None);
  let _input, action = Tui_input.step input Tui_input.Enter in
  assert (action = Tui_input.Run_command "models");
  (* plain hi + Enter submits *)
  let input =
    { (Tui_input.create ~width:80 ()) with text = "hi"; cursor = 2 }
  in
  let _input, action = Tui_input.step input Tui_input.Enter in
  assert (
    match action with
    | Tui_input.Submit { text = "hi"; _ } -> true
    | _ -> false);
  (* ctrl+j inserts a newline instead of submitting *)
  let input, action =
    Tui_input.step input Tui_input.Newline
  in
  assert (action = Tui_input.Continue);
  assert (input.Tui_input.text = "hi\n");
  (* dependency gate: empty PATH -> required missing, exit;
     first-run list names every dependency *)
  let code, message = Deps.check ~path:(Some "/nonexistent") () in
  assert (code = Some 1);
  assert (String.length message > 0);
  let first = Deps.first_run_message ~path:(Some "/nonexistent") () in
  List.iter
    (fun name ->
      let rec contains i =
        i + String.length name <= String.length first
        && (String.sub first i (String.length name) = name
            || contains (i + 1))
      in
      assert (contains 0))
    [ "sqlite3"; "curl"; "zstd"; "ffmpeg"; "git"; "bun or node" ];
  print_endline "test_tui_fix ok"
