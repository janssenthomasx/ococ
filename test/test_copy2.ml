open Ocaml_opencode_lib

let () =
  (* U+29C9 copy glyph reserves two cells so wide-rendering
     terminals do not clip its right half *)
  assert (Tui_util.grapheme_width "\u{29c9}" = 2);
  assert (Tui_util.string_width " \u{29c9}" = 3);
  (* toast auto-dismiss: original ui/toast.tsx duration ?? 5000 *)
  let session = Session.create_new ~title:"Copy" () in
  let tui =
    Tui.create ~model:"m" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let st = Tui_app.create ~width:80 ~height:30 tui in
  let t0 = Unix.gettimeofday () in
  let st =
    Tui_app.show_toast ~now:(t0 *. 1000.0) st
      (Tui_screens.toast_make ~variant:Tui_screens.Toast_success
         "Copied to clipboard")
  in
  assert (Tui_app.toast_active st);
  let st = Tui_app.tick ~now:(t0 +. 4.9) st in
  assert (Tui_app.toast_active st);
  let st = Tui_app.tick ~now:(t0 +. 5.1) st in
  assert (not (Tui_app.toast_active st));
  print_endline "test_copy2 ok"
