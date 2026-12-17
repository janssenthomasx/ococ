open Ocaml_opencode_lib

let rtrim s =
  let rec go i =
    if i > 0 && s.[i - 1] = ' ' then go (i - 1) else String.sub s 0 i
  in
  go (String.length s)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

(* Decode raw terminal bytes the way Term does, so key tests cover
   the real byte sequences (CR, LF, ctrl+x, shift+tab, ...). *)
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

let decode_one bytes =
  match decode bytes with [ event ] -> event | _ -> assert false

let check_render name ~width ~height lines =
  let rendered =
    Tui_notty.render_to_string ~width ~height
      (Tui_notty.image_of_lines lines)
  in
  let rendered_lines =
    String.split_on_char '\n' rendered |> List.map rtrim
  in
  let rendered_lines =
    rendered_lines
    @ List.init (max 0 (height - List.length rendered_lines)) (fun _ -> "")
    |> List.filteri (fun i _ -> i < height)
  in
  if rendered_lines <> List.map rtrim lines then begin
    Printf.eprintf "render %s line diff\n" name;
    List.iter2
      (fun e r -> if e <> r then Printf.eprintf "  %S <> %S\n" e r)
      (List.map rtrim lines) rendered_lines;
    assert false
  end

let () =
  (* rendering: plain lines round-trip 1:1, home/narrow/session/dialog *)
  let home =
    Tui.create ~directory:"/home/hatch/workspace/ocaml-opencode"
      ~color_enabled:false (Session.create_new ())
  in
  check_render "home" ~width:80 ~height:24
    (Tui.render_lines ~color:false ~width:80 ~height:24 home);
  check_render "home narrow" ~width:40 ~height:20
    (Tui.render_lines ~color:false ~width:40 ~height:20 home);
  let session = Session.create_new () in
  Session.add_user session "hello opencode";
  Session.add_assistant session "hi, same interface";
  let chat =
    Tui.create ~directory:"/home/hatch/workspace/ocaml-opencode"
      ~color_enabled:false session
  in
  check_render "session" ~width:80 ~height:24
    (Tui.render_lines ~color:false ~width:80 ~height:24 chat);
  let palette = Tui_dialog.command_palette ~color_enabled:false () in
  check_render "dialog" ~width:80 ~height:24
    (Tui_dialog.render_lines ~color:false ~width:80 ~height:24 palette);
  (* colored lines keep truecolor through the adapter *)
  let colored =
    Tui.create ~directory:"/x" ~color_enabled:true (Session.create_new ())
  in
  let ansi =
    Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width:80 ~height:24
      (Tui_notty.image_of_state ~width:80 ~height:24 colored)
  in
  assert (contains ansi "\027[");
  assert (contains ansi "38;2;");
  (* and strip back to the same visible text under Cap.dumb *)
  check_render "colored dumb" ~width:80 ~height:24
    (Tui.render_lines ~color:false ~width:80 ~height:24 colored);

  (* CR/LF normalization: CR submits, LF (ctrl+j) is a newline char *)
  assert (Tui_notty.tui_key_of_event (decode_one "\r") = Some Tui.Enter);
  assert (
    Tui_notty.tui_key_of_event (decode_one "\n") = Some (Tui.Char "\n"));
  assert (Tui_notty.tui_key_of_event (decode_one "\003") = Some Tui.Ctrl_c);
  assert (Tui_notty.tui_key_of_event (decode_one "\004") = Some Tui.Ctrl_d);
  assert (Tui_notty.tui_key_of_event (decode_one "\027") = Some Tui.Escape);
  assert (
    Tui_notty.tui_key_of_event (decode_one "\127") = Some Tui.Backspace);
  assert (
    Tui_notty.tui_key_of_event (decode_one "\xe4\xb8\xad")
    = Some (Tui.Char "\xe4\xb8\xad"));
  assert (Tui_notty.dialog_key_of_event (decode_one "\r") = Tui_dialog.Enter);
  assert (Tui_notty.dialog_key_of_event (decode_one "\n") = Tui_dialog.Other);
  assert (
    Tui_notty.dialog_key_of_event (decode_one "\x10") = Tui_dialog.Ctrl_p);
  assert (
    Tui_notty.dialog_key_of_event (decode_one "\x0e") = Tui_dialog.Ctrl_n);
  assert (
    Tui_notty.dialog_key_of_event (decode_one "\027[A") = Tui_dialog.Up);
  assert (
    Tui_notty.dialog_key_of_event (decode_one "\027[6~")
    = Tui_dialog.Page_down);
  assert (
    Tui_notty.global_key_of_event (decode_one "\x18")
    = Tui_dialog.Char "\024");

  (* app step: typing + CR submits, LF appends newline without submit *)
  let app = Tui_notty.create_app home in
  let app, _ = Tui_notty.step_app app (decode_one "h") in
  let app, _ = Tui_notty.step_app app (decode_one "i") in
  assert (app.tui.input = "hi");
  let app, action = Tui_notty.step_app app (decode_one "\n") in
  assert (action = Tui_notty.Continue && app.tui.input = "hi\n");
  let app, action = Tui_notty.step_app app (decode_one "\r") in
  assert (action = Tui_notty.Submit "hi" && app.tui.input = "");
  (* shift+tab cycles agents; ctrl+c exits *)
  let _, action = Tui_notty.step_app app (decode_one "\027[Z") in
  assert (action = Tui_notty.Command "agent.cycle");
  let _, action = Tui_notty.step_app app (decode_one "\003") in
  assert (action = Tui_notty.Exit);
  let _, action = Tui_notty.step_app app `End in
  assert (action = Tui_notty.Exit);

  (* ctrl+p opens the palette; inside it ctrl+p/ctrl+n move, typing
     filters, CR selects the command and closes *)
  let app, action = Tui_notty.step_app app (decode_one "\x10") in
  assert (action = Tui_notty.Continue && Option.is_some app.dialog);
  let app, _ = Tui_notty.step_app app (decode_one "\x0e") in
  (match app.dialog with
   | Some dialog -> assert (dialog.selected = 1)
   | None -> assert false);
  let app, _ = Tui_notty.step_app app (decode_one "\x10") in
  (match app.dialog with
   | Some dialog -> assert (dialog.selected = 0)
   | None -> assert false);
  let app =
    List.fold_left
      (fun app c ->
        fst (Tui_notty.step_app app (decode_one (String.make 1 c))))
      app [ 'm'; 'o'; 'd'; 'e'; 'l' ]
  in
  let app, action = Tui_notty.step_app app (decode_one "\r") in
  assert (action = Tui_notty.Command "model.list");
  assert (Option.is_none app.dialog);
  (* esc closes the palette without a command *)
  let app, _ = Tui_notty.step_app app (decode_one "\x10") in
  let app, action = Tui_notty.step_app app (decode_one "\027") in
  assert (action = Tui_notty.Continue && Option.is_none app.dialog);

  (* leader ctrl+x: q exits, n is session.new, unknown swallowed *)
  let app, action = Tui_notty.step_app app (decode_one "\x18") in
  assert (action = Tui_notty.Continue);
  assert (match app.leader with Tui_dialog.Leader_pending _ -> true | Idle -> false);
  let app, action = Tui_notty.step_app app (decode_one "n") in
  assert (action = Tui_notty.Command "session.new");
  assert (app.leader = Tui_dialog.Idle && app.tui.input = "");
  let app, _ = Tui_notty.step_app app (decode_one "\x18") in
  let app, action = Tui_notty.step_app app (decode_one "z") in
  assert (action = Tui_notty.Continue && app.tui.input = "");
  let app, _ = Tui_notty.step_app app (decode_one "\x18") in
  let app, action = Tui_notty.step_app app (decode_one "q") in
  assert (action = Tui_notty.Exit && app.leader = Tui_dialog.Idle);

  (* bracketed paste: literal text incl. newline, no submit/palette *)
  let app, _ = Tui_notty.step_app app (`Paste `Start) in
  let app, _ = Tui_notty.step_app app (decode_one "a") in
  let app, action = Tui_notty.step_app app (decode_one "\r") in
  assert (action = Tui_notty.Continue);
  let app, _ = Tui_notty.step_app app (decode_one "b") in
  let app, _ = Tui_notty.step_app app (`Paste `End) in
  assert (app.tui.input = "a\nb" && Option.is_none app.dialog);

  (* mouse and resize are tracked, not interpreted *)
  let app, action =
    Tui_notty.step_app app (`Mouse (`Press `Left, (10, 5), []))
  in
  assert (action = Tui_notty.Continue && app.mouse = Some (10, 5));
  let app, action = Tui_notty.step_app app (`Resize (120, 40)) in
  assert (action = Tui_notty.Continue && app.width = 120 && app.height = 40);
  assert (Option.is_some (Tui_notty.cursor_of_app app));
  let app, _ = Tui_notty.step_app app (decode_one "\x10") in
  assert (Tui_notty.cursor_of_app app = None);

  print_endline "test_tui_notty ok"
