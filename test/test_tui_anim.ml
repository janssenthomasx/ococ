open Ocaml_opencode_lib
(* Tab/control-char crash + spinner animation. *)
let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let () =
  (* crash repro: du-style tab line *)
  let img = Tui_notty.image_of_line "1.9G\t/content/sa_all/ococ" in
  let text =
    Tui_notty.render_to_string ~width:40 ~height:1 img
  in
  assert_true "tab expanded" (String.length text > 0);
  let plain, col = Tui_notty.sanitize_segment ~col:0 "1.9G\t/x" in
  assert_true "tab to stop 8" (plain = "1.9G    /x" && col = 10);
  let plain, _ = Tui_notty.sanitize_segment ~col:0 "a\001b\127c\027d" in
  assert_true "controls dropped" (plain = "abcd");
  let plain, _ =
    Tui_notty.sanitize_segment ~col:0 "a\xc2\x85b"
  in
  assert_true "c1 dropped" (plain = "ab");
  (* styled line with tab inside *)
  let img =
    Tui_notty.image_of_line "\027[38;2;255;0;0mred\ttext\027[0m plain"
  in
  ignore (Tui_notty.render_to_string ~width:40 ~height:1 img);
  (* spinner frames cycle, 80ms *)
  assert_true "interval" (Tui_message.spinner_interval_ms = 80);
  let frames =
    List.init 10 (fun i -> Tui_message.spinner_frame i)
  in
  assert_true "frames distinct"
    (List.length (List.sort_uniq compare frames) = 10);
  assert_true "frame wraps"
    (Tui_message.spinner_frame 10 = Tui_message.spinner_frame 0);
  print_endline "test_tui_anim ok"
