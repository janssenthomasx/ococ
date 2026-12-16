(* Spike: can notty render our existing Tui lines 1:1 and decode the
   original opencode keybindings? Library is only the rendering/input
   engine; layout and semantics stay in lib/tui.ml. *)

open Ocaml_opencode_lib

let rtrim s =
  let rec go i =
    if i > 0 && s.[i - 1] = ' ' then go (i - 1) else String.sub s 0 i
  in
  go (String.length s)

let render_via_notty ~width ~height lines =
  let image =
    Notty.I.vcat (List.map (Notty.I.string Notty.A.empty) lines)
  in
  let buf = Buffer.create 4096 in
  Notty.Render.to_buffer buf Notty.Cap.dumb (0, 0) (width, height) image;
  Buffer.contents buf

let check_render name ~width ~height state =
  let lines = Tui.render_lines ~color:false ~width ~height state in
  let rendered = render_via_notty ~width ~height lines in
  let rendered_lines =
    String.split_on_char '\n' rendered |> List.map rtrim
  in
  let expected = List.map rtrim lines in
  (* Render may omit trailing blank rows; pad to height. *)
  let rendered_lines =
    rendered_lines
    @ List.init
        (max 0 (height - List.length rendered_lines))
        (fun _ -> "")
  in
  let rendered_lines =
    List.filteri (fun i _ -> i < height) rendered_lines
  in
  if rendered_lines = expected then
    Printf.printf "render %-18s %dx%d  line-diff OK (%d lines)\n" name width
      height height
  else begin
    Printf.printf "render %-18s %dx%d  LINE DIFF:\n" name width height;
    List.iter2
      (fun e r ->
        if e <> r then Printf.printf "  expected %S\n  rendered %S\n" e r)
      expected rendered_lines;
    exit 1
  end

let check_ansi () =
  let image =
    Notty.I.string
      Notty.A.(fg (rgb_888 ~r:0xf5 ~g:0xa7 ~b:0x42) ++ st bold)
      "opencode"
  in
  let buf = Buffer.create 128 in
  Notty.Render.to_buffer buf Notty.Cap.ansi (0, 0) (20, 1) image;
  let out = Buffer.contents buf in
  let has_esc = String.contains out '\x1b' in
  Printf.printf "ansi truecolor+bold escape present: %b (%d bytes)\n" has_esc
    (String.length out);
  if not has_esc then exit 1

let event_to_string = function
  | `Key (`ASCII c, mods) ->
      Printf.sprintf "Key ASCII %C mods=%s" c
        (String.concat ","
           (List.map
              (function `Ctrl -> "ctrl" | `Meta -> "meta" | `Shift -> "shift")
              mods))
  | `Key (`Uchar u, mods) ->
      Printf.sprintf "Key Uchar U+%04X mods=%d" (Uchar.to_int u)
        (List.length mods)
  | `Key (`Escape, _) -> "Key Escape"
  | `Key (`Enter, _) -> "Key Enter"
  | `Key (`Tab, mods) ->
      Printf.sprintf "Key Tab mods=%s"
        (String.concat ","
           (List.map
              (function `Ctrl -> "ctrl" | `Meta -> "meta" | `Shift -> "shift")
              mods))
  | `Key (`Backspace, _) -> "Key Backspace"
  | `Key (`Arrow dir, _) ->
      "Key Arrow "
      ^ (match dir with
        | `Up -> "up"
        | `Down -> "down"
        | `Left -> "left"
        | `Right -> "right")
  | `Key (`Function n, _) -> Printf.sprintf "Key Function %d" n
  | `Key (_, _) -> "Key other-special"
  | `Mouse _ -> "Mouse"
  | `Paste _ -> "Paste"

let decode bytes =
  let filter = Notty.Unescape.create () in
  let b = Bytes.of_string bytes in
  Notty.Unescape.input filter b 0 (Bytes.length b);
  Notty.Unescape.input filter b 0 0;
  let rec collect acc =
    match Notty.Unescape.next filter with
    | `Await | `End -> List.rev acc
    | #Notty.Unescape.event as event -> collect (event :: acc)
  in
  collect []

let check_keys () =
  let cases =
    [
      ("ctrl+x leader", "\x18");
      ("ctrl+p palette", "\x10");
      ("ctrl+c exit", "\x03");
      ("ctrl+d exit", "\x04");
      ("ctrl+j newline", "\n");
      ("shift+tab agents", "\x1b[Z");
      ("esc", "\x1b");
      ("arrow up", "\x1b[A");
      ("arrow down", "\x1b[B");
      ("arrow right", "\x1b[C");
      ("arrow left", "\x1b[D");
      ("enter", "\r");
      ("tab", "\t");
      ("backspace", "\x7f");
      ("utf8 chinese", "\xe4\xb8\xad\xe6\x96\x87");
      ("ascii", "a");
    ]
  in
  List.iter
    (fun (name, bytes) ->
      let events = decode bytes in
      Printf.printf "key %-16s -> %s\n" name
        (String.concat "; " (List.map event_to_string events));
      if events = [] then begin
        Printf.printf "  NO EVENT DECODED\n";
        exit 1
      end)
    cases

let () =
  let home =
    Tui.create ~directory:"/home/hatch/workspace/ocaml-opencode"
      (Session.create_new ())
  in
  check_render "home" ~width:80 ~height:24 home;
  check_render "home narrow" ~width:40 ~height:20 home;
  let session = Session.create_new () in
  Session.add_user session "hello opencode";
  Session.add_assistant session "hi, same interface";
  let chat =
    Tui.create ~directory:"/home/hatch/workspace/ocaml-opencode" session
  in
  check_render "session" ~width:80 ~height:24 chat;
  check_ansi ();
  check_keys ();
  print_endline "notty_spike ok"
