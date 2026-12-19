(* par92: Shell tab Enter opens DialogShellOutput.
   Original: shell-tab.tsx composer.shell.select (return) and
   mouse-up call dialog.replace(DialogShellOutput); the dialog
   (dialog-shell-output.tsx) shows command + status, the last
   64KiB of output with an omitted marker, and polls every 1s.
   Before par92 Composer_select for Shell was dropped in wiring
   and screens.shell_view was never set. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let append_file path text =
  let oc = open_out_gen [ Open_append; Open_binary ] 0o644 path in
  output_string oc text;
  close_out oc

let () =
  Background_jobs.clear ();
  let session = Session.create_new ~title:"shell" () in
  ignore (Session.add_message session (Message.user "run it"));
  let tui =
    Tui.create ~agent:"build" ~model:"iceman-free" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  let path = Filename.temp_file "par92-shell" ".log" in
  (* >64KiB: head must be omitted, tail kept *)
  write_file path (String.make (70 * 1024) 'a' ^ "\ntail-marker\n");
  let job =
    Background_jobs.register ~session_id:session.Session.id
      ~kind:Background_jobs.Shell ~id:"shell_par92"
      ~command:"sleep 100" ~path ()
  in
  (* composer opens on Shell, Enter (ctrl-M return) opens dialog *)
  let state, _ = Tui_app.dispatch_command state "session.child.first" in
  assert (state.Tui_app.composer.active_tab = Tui_sidebar.Shell);
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  assert (action = Tui_app.Continue);
  (match state.Tui_app.panel with
   | Some (Tui_app.Shell_output, _) -> ()
   | _ -> failwith "par92: Enter did not open Shell_output panel");
  let view =
    match state.Tui_app.screens.Tui_screens.shell_view with
    | Some view -> view
    | None -> failwith "par92: shell_view not set"
  in
  assert (view.Tui_screens.shell_command = "sleep 100");
  assert (view.Tui_screens.shell_status = Tui_screens.Shell_running);
  assert view.Tui_screens.shell_omitted;
  (match view.Tui_screens.shell_output with
   | Some output ->
       assert (String.length output <= Tui_screens.shell_page_bytes);
       assert (contains output "tail-marker")
   | None -> failwith "par92: output missing");
  let text =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains text "Shell output");
  assert (contains text "sleep 100");
  (* 1s poll: appended output + settle shows exited status *)
  append_file path "final-line\n";
  (job.notice_metadata) := [ ("exit", Json.Number "3") ];
  Background_jobs.settle job Background_jobs.Completed "done";
  let now = Unix.gettimeofday () +. 2. in
  let state = Tui_app.tick ~now state in
  let view =
    match state.Tui_app.screens.Tui_screens.shell_view with
    | Some view -> view
    | None -> failwith "par92: shell_view lost on tick"
  in
  assert (view.Tui_screens.shell_status = Tui_screens.Shell_exited (Some 3));
  (match view.Tui_screens.shell_output with
   | Some output -> assert (contains output "final-line")
   | None -> failwith "par92: polled output missing");
  (* missing output file: missing error, no crash *)
  Sys.remove path;
  let state = Tui_app.tick ~now:(now +. 2.) state in
  let view =
    match state.Tui_app.screens.Tui_screens.shell_view with
    | Some view -> view
    | None -> failwith "par92: shell_view lost on missing file"
  in
  assert (view.Tui_screens.shell_error = Some Tui_screens.shell_missing);
  print_endline "par92 ok"
