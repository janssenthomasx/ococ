open Ocaml_opencode_lib

let contains text sub =
  let n = String.length text and m = String.length sub in
  let rec go i = i + m <= n && (String.sub text i m = sub || go (i + 1)) in
  m = 0 || go 0

let () =
  (* wizard select paging, entriesToDisplay(cursor,total,10) *)
  assert (Cli.wizard_entries_to_display 0 3 10 = (0, 3));
  assert (Cli.wizard_entries_to_display 0 12 10 = (0, 10));
  assert (Cli.wizard_entries_to_display 5 12 10 = (0, 10));
  assert (Cli.wizard_entries_to_display 6 12 10 = (1, 11));
  assert (Cli.wizard_entries_to_display 11 12 10 = (2, 12));
  (* select frame: pointer, paging arrow, selected description *)
  let choices =
    List.init 12 (fun i ->
        (Printf.sprintf "cmd%d" i, Some (Printf.sprintf "desc%d" i)))
  in
  let frame = Cli.wizard_select_frame "Command" choices 11 in
  assert (contains frame "\027[?25l");
  assert (contains frame "? Command ›");
  assert (contains frame "❯ cmd11 - desc11");
  assert (contains frame "↑ cmd2");
  assert (not (contains frame "desc10"));
  (* confirm/toggle frames *)
  let frame =
    Cli.wizard_confirm_frame "Set Model?" ("(Y/n)", "(y/N)") false
  in
  assert (contains frame "? Set Model? › (y/N)");
  let frame =
    Cli.wizard_toggle_frame "Run this command?" "yes" "no" true
  in
  assert (contains frame "? Run this command? › yes / no");
  (* text field frame + cursor offset *)
  let field = { (Cli.wizard_field_of_string "abc") with wcursor = 1 } in
  let frame = Cli.wizard_field_frame "Name" field ~submitted:false in
  assert (contains frame "? Name › abc");
  assert (contains frame "\027[2D");
  (* erase counts wrapped rows like the original *)
  assert (Cli.wizard_erase_text "abc" 0 = "\027[2K\027[1G");
  assert (
    Cli.wizard_erase_text "abcd\nx" 2
    = "\027[2K\027[1A\027[2K\027[1A\027[2K\027[G");
  (* parseInt like JavaScript *)
  assert (Cli.wizard_parse_int "" = None);
  assert (Cli.wizard_parse_int "-" = None);
  assert (Cli.wizard_parse_int "05" = Some 5);
  assert (Cli.wizard_parse_int "5a" = Some 5);
  assert (Cli.wizard_parse_int " 7" = Some 7);
  (* wrapCommand at 88 columns *)
  let line =
    "opencode"
    :: List.init 12 (fun i -> Printf.sprintf "--flag-%02d" i)
  in
  (match Cli.wizard_wrap_command line with
  | [ first; second ] ->
      assert (
        first
        = "  $ opencode --flag-00 --flag-01 --flag-02 --flag-03 \
           --flag-04 --flag-05 --flag-06 \\");
      assert (second = "    --flag-07 --flag-08 --flag-09 --flag-10 --flag-11")
  | _ -> assert false);
  (* capability query batch: all DECRQM modes, XTGETTCAP,
     XTVERSION, kitty keyboard/graphics, DA1 last *)
  let query = Tui_notty.caps_query in
  List.iter
    (fun mode ->
      assert (contains query (Printf.sprintf "\027[?%d$p" mode)))
    [ 1016; 2027; 2031; 1004; 2004; 2026 ];
  assert (contains query "\027P+q524742;5463\027\\");
  assert (contains query "\027[>q");
  assert (contains query "\027[?u");
  assert (contains query "\027_Gi=31");
  assert (
    String.sub query (String.length query - 3) 3 = "\027[c");
  (* decoder consumes the whole reply batch, records caps *)
  let decoder = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed decoder
    ("\027[?1016;2$y\027[?2027;1$y\027[?2031;0$y\027[?1004;2$y"
   ^ "\027[?2004;1$y\027[?2026;2$y"
   ^ "\027P1+r524742=312\027\\"
   ^ "\027P>|kitty(0.40.0)\027\\"
   ^ "\027[?3u"
   ^ "\027_Gi=31;OK\027\\"
   ^ "\027[?997;1n\027[I"
   ^ "\027[?62;c");
  assert (Tui_notty.decoder_next decoder = None);
  assert (Tui_notty.caps_mode_supported 1016);
  assert (Tui_notty.caps_mode_supported 2027);
  assert (not (Tui_notty.caps_mode_supported 2031));
  assert (Tui_notty.caps_mode_supported 1004);
  assert (Tui_notty.caps_mode_supported 2004);
  assert (Tui_notty.synchronized_output ());
  assert (!Tui_notty.truecolor_reported);
  assert (!Tui_notty.terminal_version = Some "kitty(0.40.0)");
  assert (!Tui_notty.kitty_keyboard_flags = Some 3);
  assert (!Tui_notty.kitty_graphics_reported);
  assert (!Tui_notty.color_scheme_reported = Some 1);
  assert (!Tui_notty.terminal_focused);
  (* split DCS reply across reads waits in pending *)
  let decoder = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed decoder "\027P>|WezTerm";
  assert (Tui_notty.decoder_next decoder = None);
  Tui_notty.decoder_feed decoder " 20240203\027\\x";
  assert (!Tui_notty.terminal_version = Some "WezTerm 20240203");
  (* cell diff: two far-apart edits emit two small runs *)
  let width = 80 in
  let row edits =
    let cells = Array.make width ' ' in
    List.iter (fun (x, c) -> cells.(x) <- c) edits;
    "\027[0;38;2;200;200;200m"
    ^ String.init width (fun i -> cells.(i))
  in
  let prev = row [] in
  let next = row [ (2, 'a'); (70, 'b') ] in
  let output = Tui_notty.row_span_output ~width ~y:3 prev next in
  assert (contains output "\027[4;3H");
  assert (contains output "\027[4;71H");
  assert (String.length output < 60);
  (* unchanged row emits nothing *)
  assert (Tui_notty.row_span_output ~width ~y:0 prev prev = "");
  (* style-only change is a cell change *)
  let styled = "\027[0;38;2;255;0;0m" ^ String.make width ' ' in
  let output = Tui_notty.row_span_output ~width ~y:0 prev styled in
  assert (contains output "255;0;0");
  print_endline "test_par23 ok"
