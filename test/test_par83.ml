(* par83: background-task TUI display (composer/tabs.ts busyCounts,
   footer.tsx live labels, shell-tab.tsx / scripts-tab.tsx).
   A running background shell (e.g. git clone) must show in the
   prompt footer and in the composer's Shell tab; session.child.first
   opens on busyTab. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let lines_text state =
  Tui_app.render_lines ~color:false ~width:120 ~height:40 state
  |> String.concat "\n"

let () =
  Background_jobs.clear ();
  let session = Session.create_new ~title:"clone" () in
  ignore (Session.add_message session (Message.user "clone it"));
  let tui =
    Tui.create ~agent:"build" ~model:"iceman-free" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  let job =
    Background_jobs.register ~session_id:session.Session.id
      ~kind:Background_jobs.Shell ~id:"shell_clone"
      ~command:"git clone https://example.com/repo.git\nsecond line" ()
  in
  (* footer live count *)
  let text = lines_text state in
  assert (contains text "1 shell");
  (* composer opens on Shell (busyTab) with the command first line *)
  let state, _ = Tui_app.dispatch_command state "session.child.first" in
  assert state.Tui_app.composer.open_;
  assert (state.Tui_app.composer.active_tab = Tui_sidebar.Shell);
  assert (
    List.assoc Tui_sidebar.Shell state.Tui_app.composer.entries
    = [ "git clone https://example.com/repo.git" ]);
  assert (
    List.assoc Tui_sidebar.Shell state.Tui_app.composer.entry_ids
    = [ "shell_clone" ]);
  let text = lines_text state in
  assert (contains text "Shell");
  assert (contains text "git clone https://example.com/repo.git");
  assert (not (contains text "No shell commands"));
  (* ctrl+d interrupts the shell job, not a session *)
  let _, action =
    Tui_app.step_term_event state (`Key (`ASCII 'd', [ `Ctrl ]))
  in
  assert (action = Tui_app.Composer_interrupt (Tui_sidebar.Shell, 0));
  (* settled job disappears from footer and tab *)
  Background_jobs.settle job Background_jobs.Completed "done";
  let text = lines_text state in
  assert (not (contains text "1 shell"));
  assert (contains text "No shell commands");
  Background_jobs.clear ();
  (* completion notice: SessionNoticeMessageV2 heading *)
  ignore
    (Session.add_message session
       (Message.synthetic
          ~metadata:
            [
              ("source", Message.String "shell");
              ("jobID", Message.String "shell_clone");
              ("state", Message.String "completed");
            ]
          ~description:"git clone https://example.com/repo.git"
          "<background-result kind=\"shell\">done</background-result>"));
  let text = lines_text state in
  assert (contains text "Shell finished");
  assert (contains text "git clone https://example.com/repo.git");
  print_endline "test_par83 ok"
