open Ocaml_opencode_lib

(* Window resize follow: the input reader must surface a
   `Resize event with the fresh size (registered through
   notty's Winch table so Term.size/render dimension update
   too), and the app must reflow tab strip/sidebar/footer to
   the new size. Regression: the reader used to replace the
   global SIGWINCH handler, freezing Term.size at startup, so
   no resize event was ever emitted and fullscreen did not
   follow. *)

let () =
  (* reader: a pending winsize becomes one Resize event *)
  let devnull_r = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  let devnull_w = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
  let term =
    Notty_unix.Term.create ~dispose:false ~mouse:false ~bpaste:false
      ~input:devnull_r ~output:devnull_w ()
  in
  let reader = Tui_notty.create_input_reader term in
  reader.Tui_notty.last_size <- (80, 24);
  reader.Tui_notty.pending_size <- Some (200, 50);
  reader.Tui_notty.resized <- true;
  assert (Tui_notty.reader_pending reader);
  (match Tui_notty.reader_event ~timeout:0.1 reader term with
  | Some (`Resize (200, 50)) -> ()
  | _ -> assert false);
  assert (reader.Tui_notty.last_size = (200, 50));
  (* same size again: no spurious resize *)
  reader.Tui_notty.pending_size <- Some (200, 50);
  reader.Tui_notty.resized <- true;
  assert (Tui_notty.take_resize reader term = None);
  (* shrink back *)
  reader.Tui_notty.pending_size <- Some (120, 40);
  reader.Tui_notty.resized <- true;
  (match Tui_notty.take_resize reader term with
  | Some (`Resize (120, 40)) -> ()
  | _ -> assert false);
  Tui_notty.release_input_reader reader;
  Notty_unix.Term.release term;
  Unix.close devnull_r;
  Unix.close devnull_w;

  (* app reflow 80x24 -> 200x50 -> 120x40 *)
  let session = Session.create_new ~title:"Resize" () in
  Session.add_user session "hi";
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:80 ~height:24 tui in
  assert (Tui_app.width state = 80 && Tui_app.height state = 24);
  assert ((Tui_app.layout state).sidebar_width = 0);
  let image = Tui_app.image_of_state state in
  assert (Notty.I.width image = 80 && Notty.I.height image = 24);

  let state, action =
    Tui_app.step_term_event state (`Resize (200, 50))
  in
  assert (action = Tui_app.Continue);
  assert (Tui_app.width state = 200 && Tui_app.height state = 50);
  (* wide: sidebar appears, content takes the rest *)
  let layout = Tui_app.layout state in
  assert (layout.sidebar_width > 0);
  assert (layout.content_width = 200 - layout.tabs_width - layout.sidebar_width);
  assert (state.input.width > 80);
  let image = Tui_app.image_of_state state in
  assert (Notty.I.width image = 200 && Notty.I.height image = 50);
  assert (
    List.length
      (Tui_app.render_lines ~color:false ~width:200 ~height:50 state)
    = 50);

  let state, _ = Tui_app.step_term_event state (`Resize (120, 40)) in
  assert (Tui_app.width state = 120 && Tui_app.height state = 40);
  assert ((Tui_app.layout state).sidebar_width = 0);
  assert ((Tui_app.layout state).content_width = 120);
  let image = Tui_app.image_of_state state in
  assert (Notty.I.width image = 120 && Notty.I.height image = 40);

  print_endline "test_resize ok"
