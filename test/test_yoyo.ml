open Ocaml_opencode_lib

(* User screenshot: prompt footer knight-rider spinner + a
   raised path cell, the whole row jumping left/right (YOYO)
   every animation frame. Root cause: Tui_util.take_width
   walked graphemes of the raw styled line, counting ANSI SGR
   parameter bytes as visible cells. Truncating the footer to
   make room for the footer slot inline (or pad_line clipping
   an overflowing content row before the sidebar cell) cut it
   after a few cells, at a point that moved with each frame's
   spinner color byte lengths, and could split an escape
   sequence. Fix: take_width is ANSI-aware (escapes pass
   through zero-width, cut appends a reset). The sidebar
   footer path also right-truncated at 38 ("/mnt/.../c");
   original FilePath maxWidth 38 is truncateFilePath segment
   compaction keeping the basename. *)

let strip = Tui_util.strip_ansi

let footer_line frame =
  let left =
    " " ^ Tui_message.knight_rider_line ~frame () ^ " "
    ^ Tui_message.interrupt_hint ~armed:false ()
  in
  let hints = "shift+tab agents  ctrl+p commands" in
  let gap = 80 - 23 - String.length hints in
  left ^ String.make gap ' ' ^ hints

let () =
  (* spinner glyphs are one cell in both width tables, every
     frame; the footer visible width never changes *)
  assert (Tui.text_width "\u{25a0}" = 1);
  assert (Tui.text_width "\u{2b1d}" = 1);
  for frame = 0 to 53 do
    assert (Tui.text_width (footer_line frame) = 80)
  done;
  (* footer slot inline composition (tui_app prompt_footer):
     truncate the footer to the room left of the inline path;
     the path offset must be identical on every frame *)
  let inline = "/mnt/d/projects/codex-ultra/packages/c" in
  let room = 80 - Tui.text_width inline - 2 in
  let offsets =
    List.init 54 (fun frame ->
        let first = Tui.truncate room (footer_line frame) in
        assert (Tui.text_width first = room);
        (* no split escape: stripped text is the plain prefix *)
        assert (
          strip first
          = Tui_util.take_width (strip (footer_line frame)) room);
        Tui.text_width first + 2)
  in
  assert (List.for_all (fun offset -> offset = room + 2) offsets);
  (* pad_line clipping an overflowing styled row keeps the
     exact cell width, so the sidebar cell after it is static *)
  for frame = 0 to 53 do
    let line =
      "  " ^ " " ^ Tui_message.knight_rider_line ~frame () ^ " "
      ^ Tui_message.interrupt_hint ~armed:false ()
      ^ " shift+tab agents  ctrl+p commands  "
    in
    let clipped = Tui.pad 44 line in
    assert (Tui.text_width clipped = 44);
    assert (strip clipped = Tui_util.take_width (strip line) 44)
  done;
  (* plain-text truncation unchanged, wide graphemes count 2 *)
  assert (Tui.truncate 5 "hello world" = "hello");
  assert (Tui.truncate 5 "hello" = "hello");
  assert (Tui.truncate 5 "a\u{4e2d}b\u{6587}c" = "a\u{4e2d}b");
  assert (Tui.truncate 0 "hello" = "");
  (* truncateFilePath (ui/file-path.tsx): basename survives *)
  assert (
    Tui_util.truncate_file_path "/mnt/d/projects/codex-ultra/packages/cxu" 38
    = "/\u{2026}/d/projects/codex-ultra/packages/cxu");
  assert (Tui_util.truncate_file_path "/home/user/project" 38 = "/home/user/project");
  assert (
    Tui.text_width
      (Tui_util.truncate_file_path "/a/very/long/path/to/some/file.txt" 20)
    <= 20);
  assert (
    Tui_util.truncate_file_path "C:\\Users\\someone\\projects\\app" 20
    = "C:\\\u{2026}\\s\u{2026}\\projects\\app");
  print_endline "test_yoyo ok"
