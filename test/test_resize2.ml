open Ocaml_opencode_lib

(* Resize refresh gaps after the SIGWINCH fix: dialog ghost
   cells (no full repaint on size change), plugin dialog
   ignoring Resize, mini painting at the startup COLUMNS width
   and never waking idle on SIGWINCH. *)

let () =
  (* mini terminal_size: live winsize beats stale COLUMNS.
     In the test harness stdout is not a tty, so winsize is
     None and the env fallback applies; assert that contract
     and that a set COLUMNS is honoured only as fallback. *)
  Unix.putenv "COLUMNS" "111";
  Unix.putenv "LINES" "33";
  let width, height = Mini.terminal_size () in
  (match Notty_unix.winsize Unix.stdout with
   | Some (w, h) -> assert (width = w && height = h)
   | None -> assert (width = 111 && height = 33));

  (* mini read_key wakes on resize as Other (idle repaint);
     non-tty harness: size comes from COLUMNS fallback *)
  let r, w = Unix.pipe () in
  let sender =
    Thread.create
      (fun () ->
        Thread.delay 0.1;
        Unix.putenv "COLUMNS" "200")
      ()
  in
  (match Notty_unix.winsize Unix.stdout with
   | Some _ ->
       (* tty: winsize wins, env change is not a resize; feed a
          key instead so the read returns *)
       ignore (Unix.write w (Bytes.of_string "x") 0 1);
       assert (Mini.read_key r = Mini.Char "x")
   | None -> assert (Mini.read_key r = Mini.Other));
  Thread.join sender;
  Unix.putenv "COLUMNS" "111";
  Unix.close r;
  Unix.close w;

  (* app: dialog open, resize reflows dialog + prompt layout *)
  let session = Session.create_new ~title:"Resize2" () in
  Session.add_user session "hi";
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:200 ~height:50 tui in
  let state, _ =
    Tui_app.step_term_event state
      (`Key (`ASCII 'p', [ `Ctrl ]))
  in
  let state, action =
    Tui_app.step_term_event state (`Resize (80, 24))
  in
  assert (action = Tui_app.Continue);
  assert (Tui_app.width state = 80 && Tui_app.height state = 24);
  let image = Tui_app.image_of_state state in
  assert (Notty.I.width image = 80 && Notty.I.height image = 24);
  let state, _ =
    Tui_app.step_term_event state (`Resize (200, 50))
  in
  let image = Tui_app.image_of_state state in
  assert (Notty.I.width image = 200 && Notty.I.height image = 50);
  print_endline "test_resize2 ok"
